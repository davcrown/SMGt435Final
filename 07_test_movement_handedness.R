# 07_test_movement_handedness.R
# Tests whether the effect of pitch movement (hvb, ivb) on umpire miss
# probability depends on the batter/pitcher handedness matchup.
#
#   m_base : te(hvb, ivb) shared by all matchups + stand + p_throws  (from 03)
#   m_mv   : separate te(hvb, ivb) surface for each of the 4 matchups
#            (RHP-RHB, RHP-LHB, LHP-RHB, LHP-LHB) + matchup main effect
#
# Horizontal break is signed by direction, so the same number means arm-side
# run for one hand and glove-side for the other. A shared surface can't
# capture that; the by-matchup surface can.
#
# Both models use the same game-level train/test split as 03_fit_hgam.R.

suppressPackageStartupMessages({
  library(dplyr)
  library(mgcv)
})

DATA_DIR <- "data"

model_df <- readRDS(file.path(DATA_DIR, "model_df_2026.rds")) |>
  mutate(matchup = interaction(p_throws, stand, sep = "HP-", lex.order = TRUE),
         matchup = factor(paste0(matchup, "HB")))
models <- readRDS(file.path(DATA_DIR, "hgam_models_2026.rds"))
m_base <- models$m_base

train_df <- model_df |> filter(!game_id %in% models$test_game_ids)
test_df  <- model_df |> filter( game_id %in% models$test_game_ids)

t0 <- Sys.time()
m_mv <- bam(
  ump_missed ~ te(plate_x, norm_z, bs = c("cr", "cr"), k = c(10, 10)) +
    matchup +
    te(hvb, ivb, by = matchup, bs = c("cr", "cr"), k = c(6, 6)) +
    count_str,
  data     = train_df,
  family   = binomial(link = "logit"),
  method   = "fREML",
  discrete = TRUE,
  nthreads = 4
)
cat(sprintf("m_mv fit in %.1f min\n", as.numeric(difftime(Sys.time(), t0, units = "mins"))))

# --- In-sample comparison ------------------------------------------------------
cat("\n== AIC (training data; lower is better) ==\n")
print(AIC(m_base, m_mv))

cat("\n== m_mv smooth terms ==\n")
print(summary(m_mv)$s.table)

# --- Out-of-sample comparison --------------------------------------------------
log_loss <- function(y, p) {
  p <- pmin(pmax(p, 1e-15), 1 - 1e-15)
  -(y * log(p) + (1 - y) * log(1 - p))
}

test_df <- test_df |>
  mutate(
    p_base = as.numeric(predict(m_base, newdata = test_df, type = "response")),
    p_mv   = as.numeric(predict(m_mv,   newdata = test_df, type = "response")),
    ll_base = log_loss(ump_missed, p_base),
    ll_mv   = log_loss(ump_missed, p_mv)
  )

# Paired bootstrap over test GAMES for the log-loss difference
set.seed(2026)
game_ll <- test_df |>
  group_by(game_id) |>
  summarise(n = n(), d = sum(ll_mv - ll_base), .groups = "drop")
boot_diff <- replicate(2000, {
  g <- game_ll[sample.int(nrow(game_ll), replace = TRUE), ]
  sum(g$d) / sum(g$n)
})

overall <- tibble(
  model    = c("m_base (shared movement)", "m_mv (movement x matchup)"),
  n_test   = nrow(test_df),
  log_loss = c(mean(test_df$ll_base), mean(test_df$ll_mv)),
  brier    = c(mean((test_df$ump_missed - test_df$p_base)^2),
               mean((test_df$ump_missed - test_df$p_mv)^2))
)
cat("\n== Held-out games ==\n")
print(overall)
cat(sprintf("\nLog-loss change (m_mv - m_base): %.5f  95%% CI [%.5f, %.5f]  (negative = m_mv better)\n",
            mean(boot_diff), quantile(boot_diff, 0.025), quantile(boot_diff, 0.975)))

by_matchup <- test_df |>
  group_by(matchup) |>
  summarise(
    n            = n(),
    miss_rate    = mean(ump_missed),
    ll_base      = mean(ll_base),
    ll_mv        = mean(ll_mv),
    ll_change    = ll_mv - ll_base,
    .groups = "drop"
  )
cat("\n== Held-out log-loss by matchup ==\n")
print(by_matchup)

saveRDS(list(m_mv = m_mv, overall = overall, by_matchup = by_matchup,
             boot_diff = boot_diff),
        file.path(DATA_DIR, "movement_matchup_test_2026.rds"))
