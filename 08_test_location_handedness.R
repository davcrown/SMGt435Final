# 08_test_location_handedness.R
# Tests whether the zone-location effect on umpire miss probability depends on
# handedness. plate_x is measured from the catcher's view, so "inside" and
# "outside" flip with batter side; a single shared location surface can't
# separate them.
#
#   m_base       : one te(plate_x, norm_z) for everyone             (from 03)
#   m_loc_stand  : separate location surface per batter side (2 surfaces)
#   m_loc_match  : separate location surface per matchup     (4 surfaces)
#
# All use the same game-level train/test split as 03_fit_hgam.R.

suppressPackageStartupMessages({
  library(dplyr)
  library(mgcv)
})

DATA_DIR <- "data"

model_df <- readRDS(file.path(DATA_DIR, "model_df_2026.rds")) |>
  mutate(matchup = factor(paste0(p_throws, "HP-", stand, "HB")))
models <- readRDS(file.path(DATA_DIR, "hgam_models_2026.rds"))
m_base <- models$m_base

train_df <- model_df |> filter(!game_id %in% models$test_game_ids)
test_df  <- model_df |> filter( game_id %in% models$test_game_ids)

fit <- function(formula) {
  t0 <- Sys.time()
  m <- bam(formula, data = train_df, family = binomial(link = "logit"),
           method = "fREML", discrete = TRUE, nthreads = 4)
  cat(sprintf("fit in %.1f min: %s\n",
              as.numeric(difftime(Sys.time(), t0, units = "mins")),
              deparse1(formula[[3]])))
  m
}

m_loc_stand <- fit(
  ump_missed ~ stand +
    te(plate_x, norm_z, by = stand, bs = c("cr", "cr"), k = c(10, 10)) +
    te(hvb, ivb, bs = c("cr", "cr"), k = c(6, 6)) +
    p_throws + count_str
)

m_loc_match <- fit(
  ump_missed ~ matchup +
    te(plate_x, norm_z, by = matchup, bs = c("cr", "cr"), k = c(10, 10)) +
    te(hvb, ivb, bs = c("cr", "cr"), k = c(6, 6)) +
    count_str
)

mods <- list(m_base = m_base, m_loc_stand = m_loc_stand, m_loc_match = m_loc_match)

# --- In-sample comparison ------------------------------------------------------
cat("\n== AIC (training data; lower is better) ==\n")
print(AIC(m_base, m_loc_stand, m_loc_match))

cat("\n== m_loc_match smooth terms ==\n")
print(summary(m_loc_match)$s.table)

# --- Out-of-sample comparison --------------------------------------------------
log_loss <- function(y, p) {
  p <- pmin(pmax(p, 1e-15), 1 - 1e-15)
  -(y * log(p) + (1 - y) * log(1 - p))
}

for (nm in names(mods)) {
  p <- as.numeric(predict(mods[[nm]], newdata = test_df, type = "response"))
  test_df[[paste0("p_", nm)]]  <- p
  test_df[[paste0("ll_", nm)]] <- log_loss(test_df$ump_missed, p)
}

overall <- tibble(
  model    = names(mods),
  n_test   = nrow(test_df),
  log_loss = sapply(names(mods), \(nm) mean(test_df[[paste0("ll_", nm)]])),
  brier    = sapply(names(mods), \(nm) mean((test_df$ump_missed - test_df[[paste0("p_", nm)]])^2))
)
cat("\n== Held-out games ==\n")
print(overall, width = Inf)

# Paired bootstrap over test GAMES for the log-loss difference vs m_base
set.seed(2026)
game_ll <- test_df |>
  group_by(game_id) |>
  summarise(n = n(),
            d_stand = sum(ll_m_loc_stand - ll_m_base),
            d_match = sum(ll_m_loc_match - ll_m_base),
            .groups = "drop")
boot <- replicate(2000, {
  g <- game_ll[sample.int(nrow(game_ll), replace = TRUE), ]
  c(stand = sum(g$d_stand) / sum(g$n), match = sum(g$d_match) / sum(g$n))
})
for (r in rownames(boot)) {
  cat(sprintf("Log-loss change (m_loc_%s - m_base): %.5f  95%% CI [%.5f, %.5f]  (negative = better)\n",
              r, mean(boot[r, ]), quantile(boot[r, ], 0.025), quantile(boot[r, ], 0.975)))
}

by_matchup <- test_df |>
  group_by(matchup) |>
  summarise(
    n           = n(),
    miss_rate   = mean(ump_missed),
    ll_base     = mean(ll_m_base),
    chg_stand   = mean(ll_m_loc_stand) - ll_base,
    chg_match   = mean(ll_m_loc_match) - ll_base,
    .groups = "drop"
  )
cat("\n== Held-out log-loss change vs m_base, by matchup ==\n")
print(by_matchup, width = Inf)

saveRDS(list(m_loc_stand = m_loc_stand, m_loc_match = m_loc_match,
             overall = overall, by_matchup = by_matchup, boot = boot),
        file.path(DATA_DIR, "location_matchup_test_2026.rds"))
