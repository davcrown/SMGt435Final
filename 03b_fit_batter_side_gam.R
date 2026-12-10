# 03b_fit_batter_side_gam.R
# League-average GAM with a separate zone-location surface for each batter side
# (LHB / RHB), so inside and outside corners can behave differently by side.
#
# Run after 03_fit_hgam.R: it reuses that script's game-level train/test split.
# Saves a compact model (no training data inside) that still works with predict().

suppressPackageStartupMessages({
  library(dplyr)
  library(mgcv)
})

DATA_DIR  <- "data"
MODEL_DIR <- "models"
dir.create(MODEL_DIR, showWarnings = FALSE)

model_df      <- readRDS(file.path(DATA_DIR, "model_df_2026.rds"))
test_game_ids <- readRDS(file.path(DATA_DIR, "hgam_models_2026.rds"))$test_game_ids
train_df      <- model_df |> filter(!game_id %in% test_game_ids)
test_df       <- model_df |> filter( game_id %in% test_game_ids)

m_batter_side <- bam(
  ump_missed ~ stand +
    te(plate_x, norm_z, by = stand, bs = c("cr", "cr"), k = c(10, 10)) +
    te(hvb, ivb, bs = c("cr", "cr"), k = c(6, 6)) +
    p_throws + count_str,
  data     = train_df,
  family   = binomial(link = "logit"),
  method   = "fREML",
  discrete = TRUE,
  nthreads = 4
)

# Held-out evaluation
p <- as.numeric(predict(m_batter_side, newdata = test_df, type = "response"))
y <- test_df$ump_missed
p_clip <- pmin(pmax(p, 1e-15), 1 - 1e-15)
cat(sprintf("AIC: %.0f | held-out log-loss: %.4f | Brier: %.4f | n = %d\n",
            AIC(m_batter_side),
            -mean(y * log(p_clip) + (1 - y) * log(1 - p_clip)),
            mean((y - p)^2), length(y)))

# Drop per-row training data; predict() on new data doesn't need it
compact <- m_batter_side
for (part in c("model", "y", "fitted.values", "residuals", "linear.predictors",
               "weights", "prior.weights", "offset", "wt")) {
  compact[[part]] <- NULL
}
environment(compact$formula) <- globalenv()
for (part in c("terms", "pterms", "pred.formula")) {
  if (!is.null(compact[[part]])) attr(compact[[part]], ".Environment") <- globalenv()
}

out_file <- file.path(MODEL_DIR, "gam_batter_side_2026.rds")
saveRDS(list(model = compact, test_game_ids = test_game_ids), out_file)

# Confirm the saved file predicts the same as the full model
p_saved <- as.numeric(predict(readRDS(out_file)$model, newdata = test_df, type = "response"))
stopifnot(isTRUE(all.equal(p, p_saved, tolerance = 1e-6)))
cat(sprintf("Saved %s (%.2f MB); predictions match the full model\n",
            out_file, file.size(out_file) / 1024^2))
