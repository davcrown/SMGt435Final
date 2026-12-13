# run_all.R
# Runs the pipeline in order, each script in a fresh R session so stale objects
# from .RData or earlier scripts can't leak in.
#   Rscript run_all.R        # everything
#   Rscript run_all.R 04     # start from 04_score_and_evaluate.R
#
# 03 fits only models that aren't already saved in models/; a full refit takes
# ~4-5 h, almost all of it the umpire-specific models. 07 (robustness checks)
# is optional and is not run here.

scripts <- c("01_pull_data.R",          # Stats API pitches + home-plate umpires
             "02_build_dataset.R",      # taken pitches, ABS labels, train/test split
             "03_fit_models.R",         # all GAMs (cached)
             "04_score_and_evaluate.R", # P(miss) for every pitch + held-out comparison
             "05_challenge_ev.R",       # run expectancy, challenge DP, policy evaluation
             "06_figures.R")

args  <- commandArgs(trailingOnly = TRUE)
from  <- if (length(args)) sprintf("%02d", as.integer(args[1])) else "01"
start <- which(startsWith(scripts, from))[1]
if (is.na(start)) stop("No script starts with '", from, "'")
rscript <- file.path(R.home("bin"), "Rscript")

for (s in scripts[start:length(scripts)]) {
  cat("\n==== Running", s, "====\n")
  t0 <- Sys.time()
  if (system2(rscript, c("--vanilla", shQuote(s))) != 0) stop(s, " failed")
  cat(sprintf("==== %s done in %.1f min ====\n", s, as.numeric(difftime(Sys.time(), t0, units = "mins"))))
}
