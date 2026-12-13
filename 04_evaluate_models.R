# 04_evaluate_models.R
# 1. Scores every taken pitch with P(called strike) from the per-batter-side
#    league-average and umpire-specific models.
# 2. Compares the called-strike models on the held-out (later) games, both as
#    predictions of the call and, derived from them, of an umpire miss.
# 3. Checks whether umpire tendencies carry over between batter sides.
# 4. Measures how far the called zone sits from the ABS side edges.

source("R/common.R")

model_df <- readRDS(data_path("model_df_2026.rds"))
mods <- list(
  pooled_league = load_model("cs_pooled_league"),
  batter_side   = load_model("cs_batter_side"),
  split_league  = load_split("cs_league"),
  split_ump     = load_split("cs_ump")
)
model_of <- function(x) if (is.null(x$model)) lapply(x, `[[`, "model") else x$model
aic_of   <- function(x) if (is.null(x$model)) sum(sapply(x, `[[`, "aic")) else x$aic   # AIC adds across sides
edf_of   <- function(x) if (is.null(x$model)) sum(sapply(x, `[[`, "edf")) else x$edf

# P(miss) implied by P(called strike): inside the ABS zone a miss is a ball call
p_miss_from_strike <- function(p_strike, in_zone) if_else(in_zone, 1 - p_strike, p_strike)

# --- 1. Score all pitches -------------------------------------------------------
pitches_scored <- model_df |>
  mutate(p_strike_league = predict_p(model_of(mods$split_league), model_df),
         p_strike_ump    = predict_p(model_of(mods$split_ump),    model_df),
         p_miss_league   = p_miss_from_strike(p_strike_league, in_zone),
         p_miss_ump      = p_miss_from_strike(p_strike_ump,    in_zone))
saveRDS(pitches_scored, data_path("pitches_scored_2026.rds"))

# --- 2. Held-out comparison -----------------------------------------------------
test_df <- pitches_scored |> filter(is_test)
train_rate <- mean(model_df$called_strike[!model_df$is_test])
labels <- c(constant      = "Constant called-strike rate (no model)",
            pooled_league = "Pooled league-average GAM",
            batter_side   = "One GAM, zone surface per batter side",
            split_league  = "Separate league-average GAM per batter side",
            split_ump     = "Separate umpire-specific HGAM per batter side")
preds <- c(list(constant = rep(train_rate, nrow(test_df))),
           lapply(mods, \(x) predict_p(model_of(x), test_df)))

results <- lapply(names(preds), \(nm) {
  p_miss <- p_miss_from_strike(preds[[nm]], test_df$in_zone)
  tibble(model = labels[[nm]],
         score(test_df$called_strike, preds[[nm]]),
         # Miss log-loss equals call log-loss by construction (the miss is the call
         # flipped inside the zone), so only the miss AUC adds information
         miss_auc = auc(test_df$ump_missed, p_miss),
         AIC = if (nm == "constant") NA else aic_of(mods[[nm]]),
         edf = if (nm == "constant") NA else edf_of(mods[[nm]]))
}) |> bind_rows()

comparisons <- tribble(
  ~question,                                ~model,         ~reference,
  "Zone surface per side vs one surface",   "batter_side",  "pooled_league",
  "Separate side models vs one surface",    "split_league", "pooled_league",
  "Umpire terms, separate side models",     "split_ump",    "split_league"
) |>
  rowwise() |>
  mutate(as_tibble(as.list(ll_diff_ci(test_df$called_strike, preds[[model]], preds[[reference]], test_df$game_id)))) |>
  ungroup()

# Same comparison restricted to borderline pitches (within 2 in of the ABS edge),
# where challenge decisions are made
bl <- abs(test_df$dist_edge) <= 2 / 12
comparisons_borderline <- comparisons |> select(question, model, reference) |>
  rowwise() |>
  mutate(as_tibble(as.list(ll_diff_ci(test_df$called_strike[bl], preds[[model]][bl], preds[[reference]][bl],
                                      test_df$game_id[bl])))) |>
  ungroup()

by_side <- lapply(names(preds)[-1], \(nm) test_df |> mutate(p = preds[[nm]]) |> group_by(stand) |>
  summarise(n = n(), log_loss = mean(log_loss_vec(called_strike, p)), auc = auc(called_strike, p), .groups = "drop") |>
  mutate(model = labels[[nm]], .before = 1)) |> bind_rows()

cat(sprintf("\n== Held-out games (%d pitches, %d games, from %s) ==\n",
            nrow(test_df), n_distinct(test_df$game_id), min(test_df$game_date)))
print(results |> mutate(across(where(is.numeric), \(x) signif(x, 5))), width = Inf)
cat("\n== Called-strike log-loss change (negative = first model better), game-bootstrap 95% CI ==\n")
print(comparisons |> mutate(across(where(is.numeric), \(x) round(x, 5))), width = Inf)
cat("\n== Same, borderline pitches only (within 2 in of the ABS edge) ==\n")
print(comparisons_borderline |> mutate(across(where(is.numeric), \(x) round(x, 5))), width = Inf)
cat("\n== Held-out results by batter side ==\n")
print(by_side |> pivot_wider(names_from = stand, values_from = c(n, log_loss, auc)), width = Inf)

# --- 3. Do umpire tendencies carry over between batter sides? ---------------------
# Each umpire's random intercept (overall strike tendency) and their called-strike
# probability on the OUTSIDE ABS border at mid-height. Outside is +x for RHB and
# -x for LHB (checked with hit-by-pitches).
umps <- sort(intersect(unique(as.character(model_df$hp_umpire[model_df$stand == "L" & !model_df$is_test])),
                       unique(as.character(model_df$hp_umpire[model_df$stand == "R" & !model_df$is_test]))))
ump_profile <- function(side, x) {
  m  <- mods$split_ump[[side]]$model
  nd <- tibble(hp_umpire = factor(umps, levels = levels(model_df$hp_umpire)), plate_x = x, norm_z = 0.5) |>
    at_reference(model_df)
  tibble(hp_umpire = umps,
         intercept = predict(m, nd, type = "terms")[, "s(hp_umpire)"],
         p_edge    = predict_p(m, nd))
}
carry <- inner_join(ump_profile("L", -ABS_EDGE_X), ump_profile("R", ABS_EDGE_X),
                    by = "hp_umpire", suffix = c("_L", "_R"))
carry_summary <- c(n_umpires = nrow(carry),
                   r_intercept = cor(carry$intercept_L, carry$intercept_R),
                   r_outside_edge = cor(carry$p_edge_L, carry$p_edge_R),
                   sd_edge_LHB = sd(carry$p_edge_L), sd_edge_RHB = sd(carry$p_edge_R))
cat("\n== Umpire tendencies across batter sides ==\n"); print(round(carry_summary, 3))

# --- 4. Called zone vs the ABS side edges -------------------------------------------
# 50% contour of the league-average called-strike models along fine horizontal
# lines at three heights. Inches; positive = umpires call it wider than ABS.
cs <- model_of(mods$split_league)
edge_shift <- expand_grid(stand = c("L", "R"), norm_z = c(0.25, 0.5, 0.75),
                          plate_x = seq(-1.3, 1.3, by = 0.002)) |>
  at_reference(model_df)
edge_shift <- edge_shift |>
  mutate(p_strike = predict_p(cs, edge_shift)) |>
  group_by(stand, norm_z) |>
  summarise(left_in  = 12 * (-ABS_EDGE_X - min(plate_x[p_strike >= 0.5])),
            right_in = 12 * (max(plate_x[p_strike >= 0.5]) - ABS_EDGE_X), .groups = "drop") |>
  mutate(inside_edge_in  = if_else(stand == "R", left_in,  right_in),   # inside is -x for RHB
         outside_edge_in = if_else(stand == "R", right_in, left_in)) |>
  select(stand, norm_z, inside_edge_in, outside_edge_in)
cat("\n== Called zone vs ABS side edges (inches; + = wider than ABS) ==\n"); print(edge_shift)

saveRDS(list(results = results, comparisons = comparisons, comparisons_borderline = comparisons_borderline,
             by_side = by_side, carry = carry, carry_summary = carry_summary, edge_shift = edge_shift),
        data_path("model_eval_2026.rds"))
