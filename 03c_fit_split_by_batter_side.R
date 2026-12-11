# 03c_fit_split_by_batter_side.R
# Fits two fully separate league-average GAMs: one on left-handed batters and
# one on right-handed batters. Unlike 03b (one model with a zone shape per
# side), every term here -- zone, movement, pitcher hand, count, and the
# amount of smoothing -- is free to differ by batter side.
#
# Compared on the same held-out games (from 03_fit_hgam.R) with:
#   - pooled m_base (03): one zone shape for all batters
#   - 03b: one model, separate zone shape per batter side
# Also plots each side's effective called-strike zone.
#
# Run after 03_fit_hgam.R and 03b_fit_batter_side_gam.R.

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(mgcv)
  library(ggplot2)
})

DATA_DIR   <- "data"
MODEL_DIR  <- "models"
OUTPUT_DIR <- "output"
dir.create(MODEL_DIR,  showWarnings = FALSE)
dir.create(OUTPUT_DIR, showWarnings = FALSE)

zone_half_width <- 17 / 2 / 12
ball_radius     <- 1.45 / 12

model_df <- readRDS(file.path(DATA_DIR, "model_df_2026.rds"))
hgam     <- readRDS(file.path(DATA_DIR, "hgam_models_2026.rds"))
test_ids <- hgam$test_game_ids
train_df <- model_df |> filter(!game_id %in% test_ids)
test_df  <- model_df |> filter( game_id %in% test_ids)

# --- 1. Fit one model per batter side -----------------------------------------
fit_side <- function(side) {
  t0 <- Sys.time()
  m <- bam(
    ump_missed ~ te(plate_x, norm_z, bs = c("cr", "cr"), k = c(10, 10)) +
      te(hvb, ivb, bs = c("cr", "cr"), k = c(6, 6)) +
      p_throws + count_str,
    data     = train_df |> filter(stand == side),
    family   = binomial(link = "logit"),
    method   = "fREML",
    discrete = TRUE,
    nthreads = 4
  )
  cat(sprintf("%sHB model: %d training pitches, fit in %.1f min\n", side,
              nrow(m$model), as.numeric(difftime(Sys.time(), t0, units = "mins"))))
  m
}
models <- list(L = fit_side("L"), R = fit_side("R"))

predict_split <- function(models, newdata) {
  p <- numeric(nrow(newdata))
  for (side in names(models)) {
    i <- newdata$stand == side
    p[i] <- as.numeric(predict(models[[side]], newdata = newdata[i, ], type = "response"))
  }
  p
}

# --- 2. Compare on held-out games ------------------------------------------------
side_model <- readRDS(file.path(MODEL_DIR, "gam_batter_side_2026.rds"))$model

preds <- list(
  "Pooled GAM (m_base)"                      = predict(hgam$m_base, newdata = test_df, type = "response"),
  "One GAM, zone shape per side (03b)"       = predict(side_model,  newdata = test_df, type = "response"),
  "Two separate GAMs (LHB model, RHB model)" = predict_split(models, test_df)
) |> lapply(as.numeric)

# AIC adds across independent data sets, so the two side models' sum is
# comparable with a single model fit to all the training pitches.
aic_tbl <- tibble(
  model = names(preds),
  AIC   = c(AIC(hgam$m_base), AIC(side_model), AIC(models$L) + AIC(models$R)),
  edf   = c(sum(hgam$m_base$edf), sum(side_model$edf), sum(models$L$edf) + sum(models$R$edf))
)

y <- test_df$ump_missed
ll_vec <- function(p, yy = y) { p <- pmin(pmax(p, 1e-15), 1 - 1e-15); -(yy * log(p) + (1 - yy) * log(1 - p)) }
auc <- function(p, yy = y) { r <- rank(p); n1 <- sum(yy == 1); n0 <- sum(yy == 0)
  (sum(r[yy == 1]) - n1 * (n1 + 1) / 2) / (n1 * n0) }
ece <- function(p, yy = y, bins = 20) {
  br <- unique(quantile(p, seq(0, 1, length.out = bins + 1)))
  b  <- cut(p, br, include.lowest = TRUE)
  d  <- data.frame(p, yy, b) |> group_by(b) |> summarise(n = n(), gap = abs(mean(p) - mean(yy)))
  sum(d$n * d$gap) / sum(d$n)
}

# Paired game bootstrap vs the pooled model
ref   <- ll_vec(preds[[1]])
g_idx <- split(seq_along(y), test_df$game_id)
set.seed(2026)
boot_games <- replicate(1000, sample(names(g_idx), replace = TRUE), simplify = FALSE)
boot_ci <- function(ll) {
  d <- vapply(g_idx, function(i) sum(ll[i] - ref[i]), numeric(1)); n <- lengths(g_idx)
  bd <- vapply(boot_games, function(g) sum(d[g]) / sum(n[g]), numeric(1))
  quantile(bd, c(0.025, 0.975))
}

results <- lapply(names(preds), function(nm) {
  p <- preds[[nm]]; ll <- ll_vec(p); ci <- boot_ci(ll)
  tibble(model = nm, log_loss = mean(ll), brier = mean((y - p)^2), auc = auc(p),
         calib_error = ece(p), ll_vs_pooled = mean(ll) - mean(ref),
         ci_low = ci[[1]], ci_high = ci[[2]])
}) |> bind_rows() |> left_join(aic_tbl, by = "model")

cat("\n== Held-out games (", nrow(test_df), "pitches,", length(g_idx), "games ) ==\n")
cat("ll_vs_pooled: log-loss minus the pooled GAM's; game-bootstrap 95% CI; negative = better\n\n")
print(results |> mutate(across(c(log_loss, brier, auc, calib_error), \(x) round(x, 4)),
                        across(c(ll_vs_pooled, ci_low, ci_high), \(x) round(x, 5)),
                        across(c(AIC, edf), \(x) round(x, 1))),
      width = Inf)

by_side <- lapply(names(preds), function(nm) {
  test_df |> mutate(p = preds[[nm]]) |> group_by(stand) |>
    summarise(n = n(), miss_rate = mean(ump_missed),
              log_loss = mean(ll_vec(p, ump_missed)), auc = auc(p, ump_missed),
              .groups = "drop") |>
    mutate(model = nm, .before = 1)
}) |> bind_rows()
cat("\n== Held-out results by batter side ==\n")
print(by_side |> mutate(across(c(miss_rate, log_loss, auc), \(x) round(x, 4))), width = Inf)

# --- 3. Effective called-strike zone by batter side -------------------------------
# The miss models can't draw this: their P(miss) is smooth across the ABS edge
# while the label flips there, so a 50% line would just trace the edge. Instead
# fit a called-strike model (umpire's original call) per side, as in the
# called-strike literature. Shown for RHP, 0-0 count, league-average movement,
# average zone height.
fit_cs <- function(side) {
  bam(as.integer(orig_called_str) ~ te(plate_x, norm_z, bs = c("cr", "cr"), k = c(10, 10)) +
        te(hvb, ivb, bs = c("cr", "cr"), k = c(6, 6)) + p_throws + count_str,
      data = train_df |> filter(stand == side), family = binomial(),
      method = "fREML", discrete = TRUE, nthreads = 4)
}
cs_models <- list(L = fit_cs("L"), R = fit_cs("R"))

zone_ht   <- mean(model_df$strike_zone_top - model_df$strike_zone_bottom)
r_norm    <- ball_radius / zone_ht
grid <- expand_grid(
  stand   = c("L", "R"),
  plate_x = seq(-1.5, 1.5, length.out = 121),
  norm_z  = seq(-0.5, 1.5, length.out = 121)
) |>
  mutate(
    hvb       = mean(model_df$hvb),
    ivb       = mean(model_df$ivb),
    p_throws  = factor("R",   levels = levels(model_df$p_throws)),
    count_str = factor("0-0", levels = levels(model_df$count_str)),
    in_zone   = abs(plate_x) <= zone_half_width + ball_radius &
                norm_z >= -r_norm & norm_z <= 1 + r_norm
  )
grid$p_strike <- predict_split(cs_models, grid)
grid <- grid |>
  mutate(panel = if_else(stand == "L",
                         "Left-handed batters (inside = right side)",
                         "Right-handed batters (inside = left side)"))

p_zone <- ggplot(grid, aes(plate_x, norm_z)) +
  geom_raster(aes(fill = p_strike), interpolate = TRUE) +
  geom_contour(aes(z = p_strike), breaks = 0.5, color = "black", linewidth = 0.9) +
  annotate("rect", xmin = -zone_half_width - ball_radius, xmax = zone_half_width + ball_radius,
           ymin = -r_norm, ymax = 1 + r_norm, fill = NA, color = "white",
           linewidth = 0.6, linetype = "22") +
  facet_wrap(~ panel) +
  scale_fill_gradient(low = "#f4f1ea", high = "#1c5cab", labels = scales::percent,
                      name = "P(called\nstrike)") +
  coord_fixed(ratio = zone_ht, expand = FALSE) +
  scale_y_continuous(breaks = c(0, 0.5, 1), labels = c("Bottom", "Middle", "Top")) +
  labs(
    title    = "Effective Called-Strike Zone by Batter Side (2026)",
    subtitle = "Black line: 50% called-strike contour (umpire's original call), fit separately for LHB and RHB. Dashed: ABS zone.\nRHP, 0-0 count, league-average movement. Catcher's view.",
    x = "Horizontal location (ft from center of plate)",
    y = "Height within batter's zone"
  ) +
  theme_minimal(base_size = 11) +
  scale_x_continuous(breaks = c(-1, -0.5, 0, 0.5, 1)) +
  theme(panel.grid = element_blank(), plot.title = element_text(face = "bold"),
        plot.title.position = "plot", panel.spacing = unit(1.5, "lines"))

ggsave(file.path(OUTPUT_DIR, "07_zone_by_batter_side.png"), p_zone,
       width = 10, height = 5.6, dpi = 300, bg = "white")

# How far the 50% contour sits from the ABS side edges, by side, measured on a
# fine (0.024 in) horizontal line at three heights. Inches; + = called wider.
# Inside is negative plate_x for RHB and positive for LHB (from hit-by-pitches).
abs_edge <- zone_half_width + ball_radius
edge_shift <- expand_grid(stand = c("L", "R"), norm_z = c(0.25, 0.5, 0.75),
                          plate_x = seq(-1.3, 1.3, by = 0.002)) |>
  mutate(hvb = mean(model_df$hvb), ivb = mean(model_df$ivb),
         p_throws  = factor("R",   levels = levels(model_df$p_throws)),
         count_str = factor("0-0", levels = levels(model_df$count_str)))
edge_shift$p_strike <- predict_split(cs_models, edge_shift)
edge_shift <- edge_shift |>
  group_by(stand, norm_z) |>
  summarise(left_in  = 12 * (-abs_edge - min(plate_x[p_strike >= 0.5])),
            right_in = 12 * (max(plate_x[p_strike >= 0.5]) - abs_edge),
            .groups = "drop") |>
  mutate(height = c(`0.25` = "lower third", `0.5` = "middle", `0.75` = "upper third")[as.character(norm_z)],
         inside_edge_in  = if_else(stand == "R", left_in,  right_in),
         outside_edge_in = if_else(stand == "R", right_in, left_in))
cat("\n== Called zone vs ABS side edges (inches; positive = umpires call it wider than ABS) ==\n")
print(edge_shift |> select(stand, height, inside_edge_in, outside_edge_in) |>
        mutate(across(c(inside_edge_in, outside_edge_in), \(x) round(x, 2))))

# --- 4. Save compact models ---------------------------------------------------------
compact <- function(m) {
  for (part in c("model", "y", "fitted.values", "residuals", "linear.predictors",
                 "weights", "prior.weights", "offset", "wt")) m[[part]] <- NULL
  environment(m$formula) <- globalenv()
  for (part in c("terms", "pterms", "pred.formula")) {
    if (!is.null(m[[part]])) attr(m[[part]], ".Environment") <- globalenv()
  }
  m
}
out_file <- file.path(MODEL_DIR, "gam_split_by_batter_side_2026.rds")
saveRDS(list(models = lapply(models, compact), test_game_ids = test_ids), out_file)

p_saved <- predict_split(readRDS(out_file)$models, test_df)
stopifnot(isTRUE(all.equal(preds[[3]], p_saved, tolerance = 1e-6)))
cat(sprintf("\nSaved %s (%.2f MB); predictions match. Plot: output/07_zone_by_batter_side.png\n",
            out_file, file.size(out_file) / 1024^2))
