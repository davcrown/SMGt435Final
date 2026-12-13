# 07_robustness_checks.R  (optional; not needed by 04-06)
# Robustness checks on the miss model, all on the same game-level split:
#   A. Handedness: does movement or zone shape depend on the batter/pitcher
#      matchup, and is it better to mirror coordinates (inside/outside,
#      arm-side/glove-side) than to use raw plate coordinates?
#   B. Model family: is a GAM the right tool, compared with logistic
#      regression, a mixed-effects GLM, a random forest and XGBoost?
# Every model is compared with the pooled league-average GAM (03) on held-out
# log-loss, with a game-bootstrap 95% interval. Takes roughly 30-60 minutes.

source("R/common.R")
library(splines)
has <- function(p) requireNamespace(p, quietly = TRUE)

model_df <- readRDS(data_path("model_df_2026.rds"))
# Sign that makes RHP sinkers' horizontal break positive (arm-side)
s_arm <- sign(median(model_df$hvb[model_df$pitch_type == "SI" & model_df$p_throws == "R"], na.rm = TRUE))
model_df <- model_df |>
  mutate(matchup = factor(paste0(p_throws, "HP-", stand, "HB")),
         x_rel   = if_else(stand == "R", -plate_x, plate_x),     # + = inside for every batter
         hb_arm  = if_else(p_throws == "R", s_arm * hvb, -s_arm * hvb),   # + = arm-side for every pitcher
         stand_o = factor(stand, levels = c("R", "L"), ordered = TRUE))   # ordered: LHB difference surface
train_df <- model_df |> filter(!is_test)
test_df  <- model_df |> filter(is_test)
y <- test_df$ump_missed

preds <- list(); info <- list()
run <- function(group, name, expr) {
  t0  <- Sys.time()
  out <- tryCatch(force(expr), error = function(e) { cat(sprintf("%-48s FAILED: %s\n", name, conditionMessage(e))); NULL })
  if (is.null(out)) return(invisible(NULL))
  mins <- as.numeric(difftime(Sys.time(), t0, units = "mins"))
  is_gam <- inherits(out, "gam")
  preds[[name]] <<- if (is_gam) predict_p(out, test_df) else as.numeric(out)
  info[[name]]  <<- tibble(group = group, model = name, fit_min = mins,
                           AIC = if (is_gam) AIC(out) else NA, edf = if (is_gam) sum(out$edf) else NA)
  if (grepl("LHB difference", name)) print(round(summary(out)$s.table, 4))   # is the difference surface significant?
  cat(sprintf("%-48s %.1f min\n", name, mins))
}
league <- function(...) fit_gam(gam_formula(...), train_df)
ZONE_REL <- sub("plate_x", "x_rel", ZONE_TERM, fixed = TRUE)
by_term  <- function(term, by) sub("\\)$", sprintf(", by = %s)", by), term)

# Reference and saved models from 03
pooled <- load_model("gam_pooled_league")
run("reference", "GAM pooled (raw x + batter-side flag)", pooled$model)
run("umpire",    "HGAM pooled, per-umpire zone",          load_model("gam_pooled_ump")$model)
run("handedness", "GAM zone surface per batter side",     load_model("gam_batter_side")$model)

# --- A. Handedness ---------------------------------------------------------------
run("handedness", "GAM movement surface per matchup",
    league(ZONE_TERM, "matchup", by_term(MOVE_TERM, "matchup"), "count_str"))
run("handedness", "GAM zone surface per matchup",
    league("matchup", by_term(ZONE_TERM, "matchup"), MOVE_TERM, "count_str"))
run("handedness", "GAM mirrored x",
    league(ZONE_REL, MOVE_TERM, "stand", "p_throws", "count_str"))
run("handedness", "GAM mirrored x + LHB difference surface",
    league("stand_o", ZONE_REL, by_term(ZONE_REL, "stand_o"), MOVE_TERM, "p_throws", "count_str"))
run("handedness", "GAM mirrored x + arm-side break",
    league(ZONE_REL, sub("hvb", "hb_arm", MOVE_TERM), "stand", "p_throws", "count_str"))

# --- B. Model families ---------------------------------------------------------------
run("family", "Constant miss rate", rep(mean(train_df$ump_missed), nrow(test_df)))
run("family", "Logistic: spline of edge distance",
    predict(glm(ump_missed ~ ns(dist_edge, 8) * edge_side + count_str + stand + p_throws,
                data = train_df, family = binomial()), test_df, type = "response"))
run("umpire", "GAM + umpire random intercept",
    league(ZONE_TERM, MOVE_TERM, "s(hp_umpire, bs = 're')", "stand", "p_throws", "count_str"))
if (has("lme4")) run("umpire", "Mixed logistic: edge distance + (1 | umpire)",
    predict(lme4::glmer(ump_missed ~ ns(dist_edge, 8) * edge_side + count_str + stand + p_throws + (1 | hp_umpire),
                        data = train_df, family = binomial(), nAGQ = 0),
            test_df, type = "response", allow.new.levels = TRUE))

# Tree models get raw height, zone top/bottom and edge distance as well
tree_matrix <- function(d, x = "plate_x", h = "hvb", ump = FALSE) {
  m <- cbind(as.matrix(d[c(x, "plate_z", "norm_z", "strike_zone_top", "strike_zone_bottom", "dist_edge",
                           h, "ivb", "balls", "strikes")]),
             stand_R = as.numeric(d$stand == "R"), throws_R = as.numeric(d$p_throws == "R"))
  if (ump) m <- cbind(m, ump = as.integer(d$hp_umpire))   # crude numeric umpire ID
  m
}
if (has("xgboost")) {
  # Early stopping on 15% of the TRAINING games
  set.seed(2026)
  val_ids  <- sample(unique(train_df$game_id), round(0.15 * n_distinct(train_df$game_id)))
  fit_part <- train_df |> filter(!game_id %in% val_ids)
  val_part <- train_df |> filter(game_id %in% val_ids)
  run_xgb <- function(...) {
    dm <- function(d) xgboost::xgb.DMatrix(tree_matrix(d, ...), label = d$ump_missed)
    args <- list(params = list(objective = "binary:logistic", eval_metric = "logloss", eta = 0.05, max_depth = 6,
                               subsample = 0.8, colsample_bytree = 0.8, min_child_weight = 20, nthread = 4),
                 data = dm(fit_part), nrounds = 3000, early_stopping_rounds = 100, verbose = 0)
    args[[if ("evals" %in% names(formals(xgboost::xgb.train))) "evals" else "watchlist"]] <- list(val = dm(val_part))
    predict(do.call(xgboost::xgb.train, args), dm(test_df))
  }
  run("family",     "XGBoost",                             run_xgb())
  run("umpire",     "XGBoost + umpire ID",                 run_xgb(ump = TRUE))
  run("handedness", "XGBoost mirrored x + arm-side break", run_xgb(x = "x_rel", h = "hb_arm"))
}
if (has("ranger")) {
  rf_df <- function(d) data.frame(tree_matrix(d), y = factor(d$ump_missed))
  run("family", "Random forest",
      predict(ranger::ranger(y ~ ., data = rf_df(train_df), probability = TRUE, num.trees = 500,
                             min.node.size = 50, num.threads = 4), data = rf_df(test_df))$predictions[, "1"])
}

# --- Scoring -------------------------------------------------------------------------
ref <- preds[["GAM pooled (raw x + batter-side flag)"]]
results <- lapply(names(preds), \(nm) bind_cols(info[[nm]], score(y, preds[[nm]]),
                                                as_tibble(as.list(ll_diff_ci(y, preds[[nm]], ref, test_df$game_id))))) |>
  bind_rows() |> arrange(group, log_loss)
cat(sprintf("\n== Held-out games (%d pitches); ll_change vs pooled GAM, negative = better ==\n", length(y)))
print(results |> mutate(across(where(is.numeric), \(x) signif(x, 4))), width = Inf, n = Inf)

# Where do handedness variants help? Log-loss change vs pooled GAM by batter side and zone region
by_region <- lapply(results$model[results$group == "handedness"], \(nm) test_df |>
  mutate(d = log_loss_vec(ump_missed, preds[[nm]]) - log_loss_vec(ump_missed, ref),
         region = case_when(abs(dist_edge) > 2 / 12        ~ "away from edge",
                            dx_edge >= dz_edge & x_rel > 0 ~ "inside edge",
                            dx_edge >= dz_edge             ~ "outside edge",
                            TRUE                           ~ "top/bottom edge")) |>
  group_by(stand, region) |> summarise(n = n(), ll_change = mean(d), .groups = "drop") |>
  mutate(model = nm, .before = 1)) |> bind_rows()
cat("\n== Handedness variants: log-loss change vs pooled GAM by batter side and region ==\n")
print(by_region |> pivot_wider(names_from = c(stand, region), values_from = ll_change, id_cols = model) |>
        mutate(across(where(is.numeric), \(x) round(x, 4))), width = Inf)

saveRDS(list(results = results, by_region = by_region, s_arm = s_arm), data_path("robustness_2026.rds"))
