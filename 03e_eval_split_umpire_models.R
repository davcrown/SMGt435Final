# 03e_eval_split_umpire_models.R
# Evaluates the umpire-specific models fit separately by batter side (03d)
# against the pooled and split league-average models, on the same held-out
# games. Also checks whether each umpire's tendencies carry over between
# left- and right-handed batters.
#
# Run after 03, 03c and both sides of 03d.

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(mgcv)
})

DATA_DIR  <- "data"
MODEL_DIR <- "models"

model_df <- readRDS(file.path(DATA_DIR, "model_df_2026.rds"))
hgam     <- readRDS(file.path(DATA_DIR, "hgam_models_2026.rds"))
test_df  <- model_df |> filter(game_id %in% hgam$test_game_ids)

split_base <- readRDS(file.path(MODEL_DIR, "gam_split_by_batter_side_2026.rds"))$models
ump_files  <- c(L = "gam_ump_LHB_2026.rds", R = "gam_ump_RHB_2026.rds")
split_ump_info <- lapply(ump_files, \(f) readRDS(file.path(MODEL_DIR, f)))
split_ump  <- lapply(split_ump_info, `[[`, "model")

predict_split <- function(models, newdata) {
  p <- numeric(nrow(newdata))
  for (side in names(models)) {
    i <- newdata$stand == side
    p[i] <- as.numeric(predict(models[[side]], newdata = newdata[i, ], type = "response"))
  }
  p
}

preds <- list(
  "Pooled league-average (m_base)"      = as.numeric(predict(hgam$m_base, test_df, type = "response")),
  "Pooled umpire-specific (m_ump)"      = as.numeric(predict(hgam$m_ump,  test_df, type = "response")),
  "Split league-average (03c)"          = predict_split(split_base, test_df),
  "Split umpire-specific (03d)"         = predict_split(split_ump,  test_df)
)

aic_tbl <- tibble(
  model = names(preds),
  AIC   = c(AIC(hgam$m_base), AIC(hgam$m_ump),
            AIC(split_base$L) + AIC(split_base$R),
            split_ump_info$L$aic + split_ump_info$R$aic),
  edf   = c(sum(hgam$m_base$edf), sum(hgam$m_ump$edf),
            sum(split_base$L$edf) + sum(split_base$R$edf),
            split_ump_info$L$edf + split_ump_info$R$edf)
)

# --- Scoring --------------------------------------------------------------------
y <- test_df$ump_missed
ll_vec <- function(p, yy = y) { p <- pmin(pmax(p, 1e-15), 1 - 1e-15); -(yy * log(p) + (1 - yy) * log(1 - p)) }
auc <- function(p, yy = y) { r <- rank(p); n1 <- sum(yy == 1); n0 <- sum(yy == 0)
  (sum(r[yy == 1]) - n1 * (n1 + 1) / 2) / (n1 * n0) }
ece <- function(p, yy = y, bins = 20) {
  b <- cut(p, unique(quantile(p, seq(0, 1, length.out = bins + 1))), include.lowest = TRUE)
  d <- data.frame(p, yy, b) |> group_by(b) |> summarise(n = n(), gap = abs(mean(p) - mean(yy)))
  sum(d$n * d$gap) / sum(d$n)
}

g_idx <- split(seq_along(y), test_df$game_id)
set.seed(2026)
boot_games <- replicate(1000, sample(names(g_idx), replace = TRUE), simplify = FALSE)
diff_ci <- function(ll, ref) {
  d <- vapply(g_idx, function(i) sum(ll[i] - ref[i]), numeric(1)); n <- lengths(g_idx)
  bd <- vapply(boot_games, function(g) sum(d[g]) / sum(n[g]), numeric(1))
  c(est = sum(d) / sum(n), quantile(bd, c(0.025, 0.975)))
}

lls <- lapply(preds, ll_vec)
results <- lapply(names(preds), function(nm) {
  p <- preds[[nm]]
  tibble(model = nm, log_loss = mean(lls[[nm]]), brier = mean((y - p)^2),
         auc = auc(p), calib_error = ece(p))
}) |> bind_rows() |> left_join(aic_tbl, by = "model")

cat("\n== Held-out games (", nrow(test_df), "pitches,", length(g_idx), "games ) ==\n")
print(results |> mutate(across(c(log_loss, brier, auc, calib_error), \(x) round(x, 4)),
                        across(c(AIC, edf), \(x) round(x, 1))), width = Inf)

# Pairwise comparisons that answer specific questions
comparisons <- tribble(
  ~question,                                            ~model,                          ~reference,
  "Split umpire vs pooled umpire (does splitting help?)", "Split umpire-specific (03d)",  "Pooled umpire-specific (m_ump)",
  "Split umpire vs split league (do umpires add value?)", "Split umpire-specific (03d)",  "Split league-average (03c)",
  "Split umpire vs pooled league (combined gain)",        "Split umpire-specific (03d)",  "Pooled league-average (m_base)",
  "Pooled umpire vs pooled league (for reference)",       "Pooled umpire-specific (m_ump)", "Pooled league-average (m_base)"
)
cmp <- comparisons |>
  rowwise() |>
  mutate(ci = list(diff_ci(lls[[model]], lls[[reference]])),
         ll_change = ci[["est"]], ci_low = ci[["2.5%"]], ci_high = ci[["97.5%"]]) |>
  ungroup() |> select(question, ll_change, ci_low, ci_high)
cat("\n== Log-loss change (negative = first model better), game-bootstrap 95% CI ==\n")
print(cmp |> mutate(across(-question, \(x) round(x, 5))), width = Inf)

by_side <- lapply(names(preds), function(nm) {
  test_df |> mutate(p = preds[[nm]]) |> group_by(stand) |>
    summarise(n = n(), log_loss = mean(ll_vec(p, ump_missed)), auc = auc(p, ump_missed),
              .groups = "drop") |> mutate(model = nm, .before = 1)
}) |> bind_rows()
cat("\n== Held-out results by batter side ==\n")
print(by_side |> mutate(across(c(log_loss, auc), \(x) round(x, 4))) |>
        pivot_wider(names_from = stand, values_from = c(n, log_loss, auc)), width = Inf)

cat("\nFit time (min): LHB", round(split_ump_info$L$fit_min, 1),
    "| RHB", round(split_ump_info$R$fit_min, 1), "\n")

# --- Do umpire tendencies carry over between batter sides? ----------------------------
# Each umpire's overall miss tendency (random intercept) and his miss probability
# on the outside edge at mid-height, from the LHB and RHB models.
umps <- intersect(levels(droplevels(model_df$hp_umpire[model_df$stand == "L"])),
                  levels(droplevels(model_df$hp_umpire[model_df$stand == "R"])))
edge_x <- 17 / 24 + 1.45 / 12
profile <- function(side, x) {
  nd <- tibble(hp_umpire = factor(umps, levels = levels(model_df$hp_umpire)),
               plate_x = x, norm_z = 0.5,
               hvb = mean(model_df$hvb), ivb = mean(model_df$ivb),
               p_throws  = factor("R",   levels = levels(model_df$p_throws)),
               count_str = factor("0-0", levels = levels(model_df$count_str)))
  tm <- predict(split_ump[[side]], nd, type = "terms")
  tibble(hp_umpire = umps,
         intercept = tm[, "s(hp_umpire)"],
         p_edge    = as.numeric(predict(split_ump[[side]], nd, type = "response")))
}
# Outside edge: +x for RHB, -x for LHB (inside is -x for RHB, from hit-by-pitches)
carry <- inner_join(profile("L", -edge_x), profile("R", edge_x),
                    by = "hp_umpire", suffix = c("_L", "_R"))
cat(sprintf("\n== Umpire tendencies across batter sides (%d umpires) ==\n", nrow(carry)))
cat(sprintf("Correlation of umpire random intercepts, LHB vs RHB:          r = %.2f\n",
            cor(carry$intercept_L, carry$intercept_R)))
cat(sprintf("Correlation of outside-edge miss probability, LHB vs RHB:     r = %.2f\n",
            cor(carry$p_edge_L, carry$p_edge_R)))
cat(sprintf("Spread of outside-edge miss probability across umpires (SD):  LHB %.3f | RHB %.3f\n",
            sd(carry$p_edge_L), sd(carry$p_edge_R)))

saveRDS(list(results = results, comparisons = cmp, by_side = by_side, carry = carry),
        file.path(DATA_DIR, "split_umpire_eval_2026.rds"))
