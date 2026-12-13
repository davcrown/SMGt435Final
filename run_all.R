# run_all.R
# Runs the pipeline in order, each script in a fresh R session so stale objects
# from .RData or earlier scripts can't leak in.
#   Rscript run_all.R        # everything
#   Rscript run_all.R 04     # start from 04_score_and_evaluate.R
#
# 03 fits only models that aren't already saved in models/; a full refit takes
# ~2-3 h, almost all of it the umpire-specific models. The run-value extension
# (extensions/challenge_run_value.R) is optional and is not run here. The old
# random-split pipeline is archived in legacy/random_split_pipeline/.

scripts <- c("01_pull_data.R",          # Stats API pitches + home-plate umpires
             "02_build_dataset.R",      # taken pitches, ABS labels, train/test split
             "03_fit_models.R",         # called-strike GAMs (cached)
             "04_evaluate_models.R",    # P(called strike) for every pitch + held-out comparison
             "05_challenge_decisions.R",# perception model, challenge policies, matched comparison
             "06_figures.R",
             "07_extreme_umpires.R")    # does umpire information help more with extreme zones?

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
