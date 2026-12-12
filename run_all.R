# run_all.R
# Runs the full pipeline in order, each script in a fresh R session so stale
# objects from .RData or earlier scripts can't leak in.
#   Rscript run_all.R            # everything
#   Rscript run_all.R 04         # start from 04_scouting_viz.R
#   Rscript run_all.R 03c        # start from 03c_fit_split_by_batter_side.R
#
# Approximate run times on the 2026 season: 03 ~2 h, 03d ~2.5 h (both sides),
# everything else a few minutes. 07, 08 and 10 are standalone tests, not part
# of the pipeline.

scripts <- c("01_pull_data.R",
             "02_build_dataset.R",
             "03_fit_hgam.R",                    # pooled models + game-level train/test split
             "03b_fit_batter_side_gam.R",        # one GAM, zone shape per batter side
             "03c_fit_split_by_batter_side.R",   # separate league-average GAM per batter side
             "03d_fit_split_umpire_models.R",    # separate umpire-specific HGAM per batter side
             "03e_eval_split_umpire_models.R",   # compares pooled vs split models
             "04_scouting_viz.R",                # scores pitches with the split models
             "05_challenge_ev.R",
             "06_broader_trends_viz.R")

args  <- commandArgs(trailingOnly = TRUE)
from  <- if (length(args)) args[1] else "01"
if (grepl("^[0-9]$", from)) from <- paste0("0", from)
start <- which(startsWith(scripts, from))[1]
if (is.na(start)) stop("No script starts with '", from, "'")
rscript <- file.path(R.home("bin"), "Rscript")

for (s in scripts[start:length(scripts)]) {
  cat("\n==== Running", s, "====\n")
  t0 <- Sys.time()
  status <- system2(rscript, c("--vanilla", shQuote(s)))
  if (status != 0) stop(s, " failed with exit status ", status)
  cat(sprintf("==== %s done in %.1f min ====\n", s, as.numeric(difftime(Sys.time(), t0, units = "mins"))))
}
