# R/common.R
# Shared settings and helpers, sourced by every pipeline script.

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(mgcv)
})

for (d in c("data", "models", "output")) dir.create(d, showWarnings = FALSE)
data_path  <- function(f) file.path("data",   f)
model_path <- function(name) file.path("models", paste0(name, "_2026.rds"))

# --- 2026 ABS zone geometry (ft) ----------------------------------------------
ZONE_HALF_WIDTH <- 17 / 2 / 12          # half the plate width
BALL_RADIUS     <- 1.45 / 12
ABS_EDGE_X      <- ZONE_HALF_WIDTH + BALL_RADIUS   # a strike if any part of the ball touches the zone
ABS_PLANE_Y     <- 17 / 24              # ABS judges the pitch at mid-plate (8.5 in)
BORDERLINE_FT   <- 2 / 12               # "borderline" = within 2 in of the ABS border

# ABS call (TRUE = strike) for a ball centered at (x, z), zone limits zb..zt
abs_in_zone <- function(x, z, zb, zt) abs(x) <= ABS_EDGE_X & z >= zb - BALL_RADIUS & z <= zt + BALL_RADIUS
# Signed distance to the ABS border (ft): negative = inside the zone
abs_edge_dist <- function(x, z, zb, zt) {
  dx <- abs(x) - ABS_EDGE_X
  dz <- pmax(z - (zt + BALL_RADIUS), (zb - BALL_RADIUS) - z)
  if_else(dx <= 0 & dz <= 0, pmax(dx, dz), sqrt(pmax(dx, 0)^2 + pmax(dz, 0)^2))
}

# --- Train/test split ------------------------------------------------------------
TRAIN_SHARE <- 2 / 3   # share of games (by date) used for fitting; later games are the test set

# --- Model specification ------------------------------------------------------
# Every model shares these smooths; the variants differ only in what is added
# (handedness, umpire terms) and which pitches they are fit on. Location terms
# are additive with the rest, which 05_challenge_decisions.R relies on.
ZONE_TERM <- "te(plate_x, norm_z, bs = c('cr', 'cr'), k = c(10, 10))"
MOVE_TERM <- "te(hvb, ivb, bs = c('cr', 'cr'), k = c(6, 6))"
ump_terms <- function(n_umps) c(
  "s(hp_umpire, bs = 're')",
  sprintf("ti(plate_x, norm_z, hp_umpire, bs = c('cr', 'cr', 're'), k = c(6, 6, %d))", n_umps)
)
gam_formula <- function(..., response = "called_strike") {
  as.formula(paste(response, "~", paste(c(...), collapse = " + ")), env = globalenv())
}
fit_gam <- function(formula, data) {
  bam(formula, data = data, family = binomial(link = "logit"),
      method = "fREML", discrete = TRUE, nthreads = 4)
}

# Drops per-row training data and parts predict() never uses, so saved models
# stay small. Predictions and standard errors (from Vp) are unchanged.
compact <- function(m) {
  for (part in c("model", "y", "fitted.values", "residuals", "linear.predictors", "weights",
                 "prior.weights", "offset", "wt", "Ve", "Vc", "R")) m[[part]] <- NULL
  environment(m$formula) <- globalenv()
  for (part in c("terms", "pterms", "pred.formula"))
    if (!is.null(m[[part]])) attr(m[[part]], ".Environment") <- globalenv()
  m
}

# Fits a GAM and saves it as models/<name>_2026.rds, or loads that file if it
# already exists (several fits take hours). Returns list(model, aic, edf, ...).
fit_cached <- function(name, formula, data) {
  file <- model_path(name)
  if (file.exists(file)) { cat("Using saved", file, "\n"); return(invisible(readRDS(file))) }
  cat(sprintf("[%s] Fitting %s on %d pitches\n", format(Sys.time(), "%H:%M"), name, nrow(data)))
  t0  <- Sys.time()
  m   <- fit_gam(formula, data)
  obj <- list(model = compact(m), aic = AIC(m), edf = sum(m$edf), n = nrow(data),
              fit_min = as.numeric(difftime(Sys.time(), t0, units = "mins")))
  # A long fit should not be lost if the project drive is briefly unavailable
  backup <- file.path(Sys.getenv("LOCALAPPDATA", tempdir()), basename(file))
  saveRDS(obj, backup)
  tryCatch(saveRDS(obj, file), error = function(e)
    stop("Could not write ", file, "; the fitted model is at ", backup))
  chk <- head(data, 2000)
  stopifnot(isTRUE(all.equal(as.numeric(predict(m, chk, type = "response")),
                             as.numeric(predict(obj$model, chk, type = "response")), tolerance = 1e-6)))
  cat(sprintf("  done in %.1f min | AIC %.0f\n", obj$fit_min, obj$aic))
  invisible(obj)
}
load_model <- function(name) readRDS(model_path(name))
load_split <- function(prefix) list(L = load_model(paste0(prefix, "_LHB")), R = load_model(paste0(prefix, "_RHB")))
load_split_models <- function(prefix) lapply(load_split(prefix), `[[`, "model")   # list(L =, R =) of gam objects

# Predicted probability; `m` is one model or a list(L =, R =) of per-batter-side models
predict_p <- function(m, newdata) {
  if (inherits(m, "gam")) return(as.numeric(predict(m, newdata, type = "response")))
  p <- numeric(nrow(newdata))
  for (side in c("L", "R")) {
    i <- newdata$stand == side
    if (any(i)) p[i] <- as.numeric(predict(m[[side]], newdata[i, ], type = "response"))
  }
  p
}

# Fixed conditions for plots and model profiles: RHP, 0-0 count, average movement
at_reference <- function(grid, ref) {
  grid |> mutate(hvb = mean(ref$hvb), ivb = mean(ref$ivb),
                 p_throws  = factor("R",   levels = levels(ref$p_throws)),
                 count_str = factor("0-0", levels = levels(ref$count_str)))
}

# --- Held-out scoring ---------------------------------------------------------
log_loss_vec <- function(y, p) { p <- pmin(pmax(p, 1e-15), 1 - 1e-15); -(y * log(p) + (1 - y) * log(1 - p)) }
auc <- function(y, p) {   # Mann-Whitney U
  r <- rank(p); n1 <- as.numeric(sum(y == 1)); n0 <- as.numeric(sum(y == 0))   # numeric: n1 * n0 overflows integers
  (sum(r[y == 1]) - n1 * (n1 + 1) / 2) / (n1 * n0)
}
calib_error <- function(y, p, bins = 20) {   # expected calibration error over quantile bins
  br <- unique(quantile(p, seq(0, 1, length.out = bins + 1)))
  b  <- if (length(br) < 2) factor(rep(1, length(p))) else cut(p, br, include.lowest = TRUE)
  d  <- data.frame(p, y, b) |> group_by(b) |> summarise(n = n(), gap = abs(mean(p) - mean(y)))
  sum(d$n * d$gap) / sum(d$n)
}
score <- function(y, p) {
  tibble(log_loss = mean(log_loss_vec(y, p)), brier = mean((y - p)^2),
         auc = auc(y, p), calib_error = calib_error(y, p))
}

# Change in mean log-loss (model minus reference) with a 95% interval from
# resampling whole held-out games, since pitches within a game are correlated.
ll_diff_ci <- function(y, p, p_ref, game_id, B = 1000, seed = 2026) {
  g_idx <- split(seq_along(y), game_id)
  d <- vapply(g_idx, function(i) sum(log_loss_vec(y[i], p[i]) - log_loss_vec(y[i], p_ref[i])), numeric(1))
  n <- lengths(g_idx)
  set.seed(seed)
  boot <- replicate(B, { g <- sample(names(g_idx), replace = TRUE); sum(d[g]) / sum(n[g]) })
  c(ll_change = sum(d) / sum(n), ci_low = quantile(boot, 0.025, names = FALSE),
    ci_high = quantile(boot, 0.975, names = FALSE))
}

# Prints a table with every numeric column rounded (f = round or signif)
print_rounded <- function(df, digits, f = round, ...)
  print(df |> mutate(across(where(is.numeric), \(x) f(x, digits))), ...)
