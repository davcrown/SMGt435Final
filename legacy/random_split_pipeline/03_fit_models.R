# 03_fit_models.R
# Fits every GAM used downstream on the training games and saves each one as
# models/<name>_2026.rds. A model whose file already exists is loaded, not refit.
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

# Pooled models: one zone surface for all batters, batter side as a flag
add("gam_pooled_league", gam_formula(ZONE_TERM, MOVE_TERM, "stand", "p_throws", "count_str"), train_df)
add("gam_pooled_ump",    gam_formula(ZONE_TERM, MOVE_TERM, ump_terms(nlevels(train_df$hp_umpire)),
                                     "stand", "p_throws", "count_str"), train_df)

# One model with a separate zone surface per batter side
add("gam_batter_side", gam_formula("stand", sub("\\)$",", by = stand)", ZONE_TERM), MOVE_TERM,
                                   "p_throws", "count_str"), train_df)

# Fully separate models per batter side (used for scoring and challenge value)
for (side in c("L", "R")) {
  side_df <- train_df |> filter(stand == side) |> mutate(hp_umpire = droplevels(hp_umpire))
  tag <- paste0(side, "HB")
  add(paste0("gam_league_", tag), gam_formula(ZONE_TERM, MOVE_TERM, "p_throws", "count_str"), side_df)
  add(paste0("gam_ump_", tag),    gam_formula(ZONE_TERM, MOVE_TERM, ump_terms(nlevels(side_df$hp_umpire)),
                                              "p_throws", "count_str"), side_df)
  # Called-strike model (target = umpire's original call), used to draw each
  # side's effective zone; a miss model can't, since its label flips at the ABS edge
  add(paste0("gam_called_strike_", tag),
      gam_formula(ZONE_TERM, MOVE_TERM, "p_throws", "count_str", response = "as.integer(orig_called_str)"), side_df)
}

for (name in names(specs)) fit_cached(name, specs[[name]]$formula, specs[[name]]$data)
