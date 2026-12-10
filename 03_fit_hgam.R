library(mgcv)
library(dplyr)

model_df <- readRDS("data/model_df_2026.rds")

# 80/20 split by GAME (not by pitch), so pitches from the same game/umpire-day
# never appear in both train and test.
set.seed(2026)
game_ids      <- unique(model_df$game_id)
test_game_ids <- sample(game_ids, size = round(0.2 * length(game_ids)))
train_df      <- model_df |> filter(!game_id %in% test_game_ids)

m_base <- bam(
  ump_missed ~ te(plate_x, norm_z, bs = c("cr", "cr"), k = c(10, 10)) +
    te(hvb, ivb, bs = c("cr", "cr"), k = c(6, 6)) +
    stand + p_throws + count_str,
  data     = train_df,
  family   = binomial(link = "logit"),
  method   = "fREML",
  discrete = TRUE,
  nthreads = 4
)

m_ump <- bam(
  ump_missed ~ te(plate_x, norm_z, bs = c("cr", "cr"), k = c(10, 10)) +
    te(hvb, ivb, bs = c("cr", "cr"), k = c(6, 6)) +
    s(hp_umpire, bs = "re") +
    ti(plate_x, norm_z, hp_umpire,
       bs = c("cr", "cr", "re"),
       k  = c(6, 6, nlevels(train_df$hp_umpire))) +
    stand + p_throws + count_str,
  data     = train_df,
  family   = binomial(link = "logit"),
  method   = "fREML",
  discrete = TRUE,
  nthreads = 4
)

saveRDS(list(m_base = m_base, m_ump = m_ump, test_game_ids = test_game_ids),
        "data/hgam_models_2026.rds")
