# 10_test_mirrored_coords.R
# Compares handling batter/pitcher handedness by MIRRORING coordinates
# instead of (or in addition to) handedness flags.
#
#   x_rel  : plate_x flipped so positive = inside, negative = outside for every
#            batter. Checked with hit-by-pitches: in this data inside is
#            negative plate_x for RHB and positive for LHB, so RHB are flipped.
#   hb_arm : horizontal break flipped so positive = arm-side run for every
#            pitcher (sign set from sinkers, which run arm-side).
#
# Same game-level train/test split as 03_fit_hgam.R.

suppressPackageStartupMessages({
  library(dplyr)
  library(mgcv)
})

DATA_DIR <- "data"
has_xgb  <- requireNamespace("xgboost", quietly = TRUE)

zone_half_width <- 17 / 2 / 12
ball_radius     <- 1.45 / 12

model_df <- readRDS(file.path(DATA_DIR, "model_df_2026.rds"))

# Sign that makes RHP sinkers' horizontal break positive (arm-side)
s_arm <- sign(median(model_df$hvb[model_df$pitch_type == "SI" & model_df$p_throws == "R"], na.rm = TRUE))

model_df <- model_df |>
  mutate(
    x_rel   = if_else(stand == "R", -plate_x, plate_x),
    hb_arm  = if_else(p_throws == "R", s_arm * hvb, -s_arm * hvb),
    stand_o = factor(stand, levels = c("R", "L"), ordered = TRUE),
    dx_edge = abs(plate_x) - (zone_half_width + ball_radius),
    dz_edge = pmax(plate_z - (strike_zone_top + ball_radius),
                   (strike_zone_bottom - ball_radius) - plate_z),
    dist_edge = if_else(in_zone, pmax(dx_edge, dz_edge),
                        sqrt(pmax(dx_edge, 0)^2 + pmax(dz_edge, 0)^2))
  )

cat("Arm-side check: median hb_arm of sinkers by pitcher hand (both should be > 0)\n")
print(model_df |> filter(pitch_type == "SI") |> group_by(p_throws) |>
        summarise(n = n(), median_hb_arm = median(hb_arm, na.rm = TRUE)))

hgam     <- readRDS(file.path(DATA_DIR, "hgam_models_2026.rds"))
test_ids <- hgam$test_game_ids
train_df <- model_df |> filter(!game_id %in% test_ids)
test_df  <- model_df |> filter( game_id %in% test_ids)

gfit <- function(formula) {
  bam(formula, data = train_df, family = binomial(), method = "fREML",
      discrete = TRUE, nthreads = 4)
}
preds <- list(); gams <- list(); times <- list()
run <- function(name, expr, gam = FALSE) {
  t0 <- Sys.time()
  out <- tryCatch(force(expr), error = function(e) {
    cat(sprintf("%-44s FAILED: %s\n", name, conditionMessage(e))); NULL })
  if (is.null(out)) return(invisible(NULL))
  times[[name]] <<- as.numeric(difftime(Sys.time(), t0, units = "mins"))
  if (gam) { gams[[name]] <<- out; out <- predict(out, newdata = test_df, type = "response") }
  preds[[name]] <<- as.numeric(out)
  cat(sprintf("%-44s %.1f min\n", name, times[[name]]))
}

# --- GAMs ----------------------------------------------------------------------
run("GAM current (m_base): raw x + side flag", hgam$m_base, gam = TRUE)
times[["GAM current (m_base): raw x + side flag"]] <- NA

run("GAM zone shape per batter side (08)", gam = TRUE, gfit(
  ump_missed ~ stand + te(plate_x, norm_z, by = stand, bs = c("cr", "cr"), k = c(10, 10)) +
    te(hvb, ivb, bs = c("cr", "cr"), k = c(6, 6)) + p_throws + count_str))

run("GAM mirrored x", gam = TRUE, gfit(
  ump_missed ~ te(x_rel, norm_z, bs = c("cr", "cr"), k = c(10, 10)) +
    te(hvb, ivb, bs = c("cr", "cr"), k = c(6, 6)) + stand + p_throws + count_str))

# Shared mirrored surface + penalized LHB-minus-RHB difference surface
run("GAM mirrored x + LHB difference", gam = TRUE, gfit(
  ump_missed ~ stand_o + te(x_rel, norm_z, bs = c("cr", "cr"), k = c(10, 10)) +
    te(x_rel, norm_z, by = stand_o, bs = c("cr", "cr"), k = c(10, 10)) +
    te(hvb, ivb, bs = c("cr", "cr"), k = c(6, 6)) + p_throws + count_str))

run("GAM mirrored x + arm-side break", gam = TRUE, gfit(
  ump_missed ~ te(x_rel, norm_z, bs = c("cr", "cr"), k = c(10, 10)) +
    te(hb_arm, ivb, bs = c("cr", "cr"), k = c(6, 6)) + stand + p_throws + count_str))

run("GAM mirrored x + LHB diff + arm-side break", gam = TRUE, gfit(
  ump_missed ~ stand_o + te(x_rel, norm_z, bs = c("cr", "cr"), k = c(10, 10)) +
    te(x_rel, norm_z, by = stand_o, bs = c("cr", "cr"), k = c(10, 10)) +
    te(hb_arm, ivb, bs = c("cr", "cr"), k = c(6, 6)) + p_throws + count_str))

# --- XGBoost (early stopping on held-out training games) -----------------
if (has_xgb) {
  set.seed(2026)
  tr_games <- unique(train_df$game_id)
  val_ids  <- sample(tr_games, round(0.15 * length(tr_games)))
  fit_part <- train_df |> filter(!game_id %in% val_ids)
  val_part <- train_df |> filter( game_id %in% val_ids)

  base_cols <- c("plate_z", "norm_z", "strike_zone_top", "strike_zone_bottom",
                 "dist_edge", "ivb", "balls", "strikes")
  to_matrix <- function(d, xcol, hcol) {
    cbind(as.matrix(d[c(xcol, hcol, base_cols)]),
          stand_R = as.numeric(d$stand == "R"), throws_R = as.numeric(d$p_throws == "R"))
  }
  run_xgb <- function(xcol, hcol) {
    dtr  <- xgboost::xgb.DMatrix(to_matrix(fit_part, xcol, hcol), label = fit_part$ump_missed)
    dval <- xgboost::xgb.DMatrix(to_matrix(val_part, xcol, hcol), label = val_part$ump_missed)
    params <- list(objective = "binary:logistic", eval_metric = "logloss",
                   eta = 0.05, max_depth = 6, subsample = 0.8, colsample_bytree = 0.8,
                   min_child_weight = 20, nthread = 4)
    wl <- if ("evals" %in% names(formals(xgboost::xgb.train))) "evals" else "watchlist"
    args <- list(params = params, data = dtr, nrounds = 3000,
                 early_stopping_rounds = 100, verbose = 0)
    args[[wl]] <- list(val = dval)
    bst <- do.call(xgboost::xgb.train, args)
    predict(bst, xgboost::xgb.DMatrix(to_matrix(test_df, xcol, hcol)))
  }
  run("XGBoost raw x + raw break",           run_xgb("plate_x", "hvb"))
  run("XGBoost mirrored x + arm-side break", run_xgb("x_rel",   "hb_arm"))
} else cat("xgboost not installed: skipping XGBoost\n")

# --- Formal test of the LHB difference surface ----------------------------------
for (nm in c("GAM mirrored x + LHB difference", "GAM mirrored x + LHB diff + arm-side break")) {
  if (!is.null(gams[[nm]])) {
    cat("\n==", nm, ": smooth terms ==\n")
    print(round(summary(gams[[nm]])$s.table, 4))
  }
}

cat("\n== AIC (training data; lower is better) ==\n")
# (Computed one model at a time: AIC(m1, m2, ...) via do.call deparses the
# whole fitted objects to label rows, which hangs on models this size.)
print(tibble(model = names(gams),
             edf   = sapply(gams, \(m) sum(m$edf)),
             AIC   = sapply(gams, AIC)) |> arrange(AIC))

# --- Held-out scoring ------------------------------------------------------------
y <- test_df$ump_missed
ll_vec <- function(p) { p <- pmin(pmax(p, 1e-15), 1 - 1e-15); -(y * log(p) + (1 - y) * log(1 - p)) }
auc <- function(p) { r <- rank(p); n1 <- sum(y == 1); n0 <- sum(y == 0)
  (sum(r[y == 1]) - n1 * (n1 + 1) / 2) / (n1 * n0) }
ece <- function(p, bins = 20) {
  br <- unique(quantile(p, seq(0, 1, length.out = bins + 1)))
  b  <- if (length(br) < 2) factor(rep(1, length(p))) else cut(p, br, include.lowest = TRUE)
  d  <- data.frame(p, y, b) |> group_by(b) |> summarise(n = n(), gap = abs(mean(p) - mean(y)))
  sum(d$n * d$gap) / sum(d$n)
}

# Paired game bootstrap vs a reference model
g_idx <- split(seq_along(y), test_df$game_id)
set.seed(2026)
boot_games <- replicate(1000, sample(names(g_idx), replace = TRUE), simplify = FALSE)
boot_ci <- function(ll, ref) {
  d <- vapply(g_idx, function(i) sum(ll[i] - ref[i]), numeric(1)); n <- lengths(g_idx)
  bd <- vapply(boot_games, function(g) sum(d[g]) / sum(n[g]), numeric(1))
  quantile(bd, c(0.025, 0.975))
}

ref_gam <- ll_vec(preds[["GAM current (m_base): raw x + side flag"]])
ref_xgb <- if (!is.null(preds[["XGBoost raw x + raw break"]])) ll_vec(preds[["XGBoost raw x + raw break"]]) else NULL

results <- lapply(names(preds), function(nm) {
  p <- preds[[nm]]; ll <- ll_vec(p)
  is_xgb <- grepl("^XGBoost", nm)
  ref <- if (is_xgb && !is.null(ref_xgb)) ref_xgb else ref_gam
  ci  <- boot_ci(ll, ref)
  tibble(model = nm, compared_to = if (is_xgb) "XGBoost raw" else "GAM current",
         log_loss = mean(ll), brier = mean((y - p)^2), auc = auc(p), calib_error = ece(p),
         ll_change = mean(ll) - mean(ref), ci_low = ci[[1]], ci_high = ci[[2]],
         fit_min = times[[nm]])
}) |> bind_rows()

cat("\n== Held-out games (", nrow(test_df), "pitches,", length(g_idx), "games ) ==\n")
cat("ll_change: log-loss minus the reference model's (compared_to); game-bootstrap 95% CI; negative = better\n\n")
print(results |> mutate(across(c(log_loss, brier, auc, calib_error), \(x) round(x, 4)),
                        across(c(ll_change, ci_low, ci_high), \(x) round(x, 5)),
                        fit_min = round(fit_min, 1)),
      width = Inf, n = Inf)

# Where does mirroring help? Held-out log-loss change by batter side and edge
by_side <- test_df |>
  mutate(ll_cur = ref_gam, ll_mir = ll_vec(preds[["GAM mirrored x"]]),
         region = case_when(abs(dist_edge) > 2 / 12 ~ "away from edge",
                            dx_edge >= dz_edge & x_rel > 0 ~ "inside edge",
                            dx_edge >= dz_edge ~ "outside edge",
                            TRUE ~ "top/bottom edge")) |>
  group_by(stand, region) |>
  summarise(n = n(), miss_rate = mean(ump_missed),
            ll_change_mirrored = mean(ll_mir) - mean(ll_cur), .groups = "drop")
cat("\n== Mirrored GAM vs current GAM, by batter side and zone region ==\n")
print(by_side, width = Inf, n = Inf)

saveRDS(list(results = results, by_side = by_side, gams = gams, preds = preds, s_arm = s_arm),
        file.path(DATA_DIR, "mirrored_coords_test_2026.rds"))
