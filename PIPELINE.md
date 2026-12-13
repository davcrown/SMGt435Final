# Pipeline

Research question: which pitches should a team challenge, and does umpire-specific information help it get more challenges right? The paper's methods are in `methods_challenge_selection.md`.

| Stage | Script | Output |
|---|---|---|
| 1. Data acquisition | `01_pull_data.R` | `data/statsapi_2026.rds`, `data/umpires_2026.rds` |
| 2. Pitch location, ABS labels, challenging team, time-based split | `02_build_dataset.R` | `data/model_df_2026.rds` |
| 3. Called-strike models (league-average and umpire-specific, per batter side) | `03_fit_models.R` | `models/cs_*.rds` |
| 4. Scoring and model evaluation | `04_evaluate_models.R` | `data/pitches_scored_2026.rds`, `data/model_eval_2026.rds` |
| 5. Perception model, challenge policies, matched-usage comparison | `05_challenge_decisions.R` | `data/challenge_eval_2026.rds`, `data/challenge_scored_2026.rds` |
| 6. Figures | `06_figures.R` | `output/0*.png` |
| 7. Extreme-zone umpires | `07_extreme_umpires.R` | `data/extreme_umpires_2026.rds`, `output/09_extreme_umpires.png` |
| Extension: run value of a challenge | `extensions/challenge_run_value.R` | `data/re288_2026.rds`, `data/ext_*.rds`, `output/ext_challenge_frontier.png` |

Shared code is in `R/`: `common.R` (constants, ABS zone geometry, model terms, fitting and scoring; sourced by every script), `challenge_policy.R` (replaying threshold challenge policies on team-games; 05 and 07) and `plot_style.R` (figure palette, theme and saving; 06, 07 and the extension). `run_all.R` runs stages 1–7; run the extension separately from the project folder with `Rscript extensions/challenge_run_value.R`.

## Design in brief

- **Split.** Training games are the first two thirds of the season by date (before July 29, 2026); the 817 later games are the test set, so umpire information comes only from earlier games.
- **Models.** The outcome is the umpire's original call. P(called strike) is smooth through the ABS edge and is the likelihood the challenge model needs; P(miss) follows from it.
- **Challenge probability.** A team sees the call and the location with normal error σ (inches). Its P(overturn) is the posterior probability that the true location is on the other side of the ABS border, using a prior of where taken pitches cross the plate and either the league-average or the umpire-specific call model.
- **Policies.** Challenge when P(overturn) ≥ τ, in real pitch order, under the 2026 rule (two challenges, kept on success), scored with real misses. League-average and umpire-specific policies are compared at matched usage (teams' real usage, and 2 per team-game).
- **σ.** Reported over a grid; the headline σ is the value at which the league-average policy matches teams' real success rate.

## Archive

The earlier random-split pipeline, built on miss models and the run-value challenge program, is in `legacy/random_split_pipeline/` with its scripts, models, data outputs and figures.
