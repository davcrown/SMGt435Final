# 03d_fit_split_umpire_models.R
# Umpire-specific HGAM (same structure as m_ump in 03_fit_hgam.R), fit
# separately for left- and right-handed batters, so each umpire's zone
# adjustment can differ by batter side.
#
#   Rscript 03d_fit_split_umpire_models.R L   # fit the LHB model only
#   Rscript 03d_fit_split_umpire_models.R R   # fit the RHB model only
#   Rscript 03d_fit_split_umpire_models.R     # fit both, one after the other
#
# The two sides are independent, so they can run as two processes at once.
# Each side saves a compact model to models/gam_ump_<side>HB_2026.rds.
# Evaluate with 03e_eval_split_umpire_models.R once both exist.

suppressPackageStartupMessages({
  library(dplyr)
  library(mgcv)
})

# Absolute paths: if the project drive drops out mid-fit, a relative path stays
# broken for this process even after the drive comes back.
DATA_DIR  <- normalizePath("data")
dir.create("models", showWarnings = FALSE)
MODEL_DIR <- normalizePath("models")

args  <- commandArgs(trailingOnly = TRUE)
sides <- if (length(args)) toupper(args) else c("L", "R")
stopifnot(all(sides %in% c("L", "R")))

model_df <- readRDS(file.path(DATA_DIR, "model_df_2026.rds"))
test_ids <- readRDS(file.path(DATA_DIR, "hgam_models_2026.rds"))$test_game_ids

# Drops per-row training data and parts predict() doesn't use (the alternative
# covariance copies Ve/Vc and the fitting-time factorization R), keeping the
# saved model under GitHub's 50 MB warning size. Predictions and standard
# errors (from Vp) are unchanged.
compact <- function(m) {
  for (part in c("model", "y", "fitted.values", "residuals", "linear.predictors",
                 "weights", "prior.weights", "offset", "wt", "Ve", "Vc", "R")) m[[part]] <- NULL
  environment(m$formula) <- globalenv()
  for (part in c("terms", "pterms", "pred.formula")) {
    if (!is.null(m[[part]])) attr(m[[part]], ".Environment") <- globalenv()
  }
  m
}

for (side in sides) {
  train_df <- model_df |> filter(!game_id %in% test_ids, stand == side) |>
    mutate(hp_umpire = droplevels(hp_umpire))
  cat(sprintf("[%s] %sHB: %d training pitches, %d umpires\n",
              format(Sys.time(), "%H:%M"), side, nrow(train_df), nlevels(train_df$hp_umpire)))

  t0 <- Sys.time()
  m <- bam(
    ump_missed ~ te(plate_x, norm_z, bs = c("cr", "cr"), k = c(10, 10)) +
      te(hvb, ivb, bs = c("cr", "cr"), k = c(6, 6)) +
      s(hp_umpire, bs = "re") +
      ti(plate_x, norm_z, hp_umpire,
         bs = c("cr", "cr", "re"),
         k  = c(6, 6, nlevels(train_df$hp_umpire))) +
      p_throws + count_str,
    data     = train_df,
    family   = binomial(link = "logit"),
    method   = "fREML",
    discrete = TRUE,
    nthreads = 4
  )
  mins <- as.numeric(difftime(Sys.time(), t0, units = "mins"))
  cat(sprintf("[%s] %sHB fit in %.1f min | AIC %.0f\n", format(Sys.time(), "%H:%M"), side, mins, AIC(m)))

  out_file <- file.path(MODEL_DIR, sprintf("gam_ump_%sHB_2026.rds", side))
  obj <- list(model = compact(m), side = side, aic = AIC(m), edf = sum(m$edf),
              fit_min = mins, test_game_ids = test_ids)
  # A fit takes hours; if the project drive is unavailable when it finishes
  # (e.g. an external drive went to sleep), save a copy on the system drive.
  backup <- file.path(Sys.getenv("LOCALAPPDATA", tempdir()), basename(out_file))
  saveRDS(obj, backup)
  cat("Backup saved:", backup, "\n")
  for (attempt in 1:20) {
    ok <- tryCatch({ saveRDS(obj, out_file); TRUE }, error = function(e) FALSE)
    if (ok) break
    cat("Project drive not writable; retrying in 60 s (", attempt, "/20 )\n")
    Sys.sleep(60)
  }
  if (!ok) stop("Could not write ", out_file, "; the fitted model is at ", backup)

  # Confirm the compact model predicts like the full one
  chk <- model_df |> filter(game_id %in% test_ids, stand == side) |> slice_head(n = 5000)
  stopifnot(isTRUE(all.equal(as.numeric(predict(m, chk, type = "response")),
                             as.numeric(predict(readRDS(out_file)$model, chk, type = "response")),
                             tolerance = 1e-6)))
  cat(sprintf("Saved %s (%.1f MB)\n", out_file, file.size(out_file) / 1024^2))
}
