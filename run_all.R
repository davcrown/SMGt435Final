# run_all.R
# Runs the full pipeline in order, each script in a fresh R session so stale
# objects from .RData or earlier scripts can't leak in.
#   Rscript run_all.R            # everything
#   Rscript run_all.R 2          # start from step 02

scripts <- c("01_pull_data.R", "02_build_dataset.R", "03_fit_hgam.R",
             "04_scouting_viz.R", "05_challenge_ev.R", "06_broader_trends_viz.R")

args  <- commandArgs(trailingOnly = TRUE)
start <- if (length(args)) as.integer(args[1]) else 1L
rscript <- file.path(R.home("bin"), "Rscript")

for (s in scripts[start:length(scripts)]) {
  cat("\n==== Running", s, "====\n")
  t0 <- Sys.time()
  status <- system2(rscript, c("--vanilla", shQuote(s)))
  if (status != 0) stop(s, " failed with exit status ", status)
  cat(sprintf("==== %s done in %.1f min ====\n", s, as.numeric(difftime(Sys.time(), t0, units = "mins"))))
}
