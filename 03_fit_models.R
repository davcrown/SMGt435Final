# 03_fit_models.R
# Fits the called-strike GAMs on the training games (the first two thirds of the
# season) and saves each one as models/<name>_2026.rds. A model whose file
# already exists is loaded, not refit.
#
# The outcome is the umpire's ORIGINAL call (1 = strike). P(called strike | location)
# is smooth through the ABS edge, unlike P(miss), which jumps there, and it is
# exactly what the challenge model in 05 needs: how likely this umpire was to
# make the call we saw at each possible true location.
#
#   Rscript 03_fit_models.R            # fit whatever is missing
#   Rscript 03_fit_models.R ump_LHB    # only models whose name contains "ump_LHB"
#
# The per-side umpire models take ~1-1.5 h each, so they can run as two
# processes at once (ump_LHB / ump_RHB). Everything else takes minutes.

source("R/common.R")

model_df <- readRDS(data_path("model_df_2026.rds"))
train_df <- model_df |> filter(!is_test)
only     <- commandArgs(trailingOnly = TRUE)
wanted   <- function(name) !length(only) || any(vapply(only, grepl, logical(1), x = name, fixed = TRUE))

specs <- list()
add <- function(name, formula, data) if (wanted(name)) specs[[name]] <<- list(formula = formula, data = data)

# Batter-side specifications, league-average only (to choose how to handle side)
add("cs_pooled_league", gam_formula(ZONE_TERM, MOVE_TERM, "stand", "p_throws", "count_str"), train_df)
add("cs_batter_side",   gam_formula("stand", sub("\\)$", ", by = stand)", ZONE_TERM), MOVE_TERM,
                                    "p_throws", "count_str"), train_df)

# Fully separate models per batter side: league-average and umpire-specific
for (side in c("L", "R")) {
  side_df <- train_df |> filter(stand == side) |> mutate(hp_umpire = droplevels(hp_umpire))
  tag <- paste0(side, "HB")
  add(paste0("cs_league_", tag), gam_formula(ZONE_TERM, MOVE_TERM, "p_throws", "count_str"), side_df)
  add(paste0("cs_ump_", tag),    gam_formula(ZONE_TERM, MOVE_TERM, ump_terms(nlevels(side_df$hp_umpire)),
                                             "p_throws", "count_str"), side_df)
}

for (name in names(specs)) fit_cached(name, specs[[name]]$formula, specs[[name]]$data)
