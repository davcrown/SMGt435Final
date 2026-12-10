# 04_scouting_viz.R
# Scores 2026 taken pitches with league-average (m_base) and umpire-specific (m_ump)
# HGAM miss probabilities, computes edge distances, and evaluates model lift.

suppressPackageStartupMessages({
  library(dplyr)
  library(mgcv)
})

DATA_DIR <- "data"

model_df <- readRDS(file.path(DATA_DIR, "model_df_2026.rds"))
models   <- readRDS(file.path(DATA_DIR, "hgam_models_2026.rds"))
m_base   <- models$m_base
m_ump    <- models$m_ump

# 2026 ABS zone constants (ft)
zone_half_width <- 17 / 2 / 12   # 0.7083 ft
ball_radius     <- 1.45 / 12     # 0.1208 ft

# Predicted miss probabilities (P(umpire's call is wrong | taken pitch))
p_league <- as.numeric(predict(m_base, newdata = model_df, type = "response"))
p_ump    <- as.numeric(predict(m_ump,  newdata = model_df, type = "response"))

pitches_scored <- model_df |>
  mutate(
    # Same game-level split as 03_fit_hgam.R
    is_test = game_id %in% models$test_game_ids,

    p_overturn_league = p_league,
    p_overturn_ump    = p_ump,

    # Signed distance to 2026 ABS border (ft): negative = inside, positive = outside
    dx_edge = abs(plate_x) - (zone_half_width + ball_radius),
    dz_edge = pmax(plate_z - (strike_zone_top + ball_radius),
                   (strike_zone_bottom - ball_radius) - plate_z),
    signed_dist_edge = if_else(
      in_zone,
      pmax(dx_edge, dz_edge),
      sqrt(pmax(dx_edge, 0)^2 + pmax(dz_edge, 0)^2)
    )
  )

# Out-of-sample evaluation (Log-Loss & Brier Score)
log_loss <- function(y, p) {
  p <- pmin(pmax(p, 1e-15), 1 - 1e-15)
  -mean(y * log(p) + (1 - y) * log(1 - p), na.rm = TRUE)
}

test_df    <- pitches_scored |> filter(is_test)
train_rate <- mean(pitches_scored$ump_missed[!pitches_scored$is_test])
p_const    <- rep(train_rate, nrow(test_df))

eval_tbl <- tibble(
  model    = c("Constant miss rate (no model)",
               "League-Average HGAM (m_base)",
               "Umpire-Specific HGAM (m_ump)"),
  n_test   = nrow(test_df),
  log_loss = c(log_loss(test_df$ump_missed, p_const),
               log_loss(test_df$ump_missed, test_df$p_overturn_league),
               log_loss(test_df$ump_missed, test_df$p_overturn_ump)),
  brier    = c(mean((test_df$ump_missed - p_const)^2),
               mean((test_df$ump_missed - test_df$p_overturn_league)^2, na.rm = TRUE),
               mean((test_df$ump_missed - test_df$p_overturn_ump)^2,    na.rm = TRUE))
)

print(eval_tbl)

saveRDS(pitches_scored, file.path(DATA_DIR, "pitches_scored_2026.rds"))
saveRDS(eval_tbl,       file.path(DATA_DIR, "model_eval_2026.rds"))
cat("Saved data/pitches_scored_2026.rds (", nrow(pitches_scored), "rows)\n")
