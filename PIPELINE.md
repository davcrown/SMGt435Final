# Pipeline: methods write-up for the final paper

Each section below covers one stage of the code (script in parentheses) and is written so it can be lifted into the paper's Data and Methods sections with light editing. Numbers are from the 2026 run. Equations use LaTeX notation.

| Stage | Script | Output |
|---|---|---|
| 1. Data acquisition | `01_pull_data.R` | `data/statsapi_2026.rds`, `data/umpires_2026.rds` |
| 2. Pitch location, ABS labels, train/test split | `02_build_dataset.R` | `data/model_df_2026.rds` |
| 3. Miss-probability models | `03_fit_models.R` | `models/*.rds` |
| 4. Scoring and model evaluation | `04_score_and_evaluate.R` | `data/pitches_scored_2026.rds`, `data/model_eval_2026.rds` |
| 5. Run values and challenge strategy | `05_challenge_ev.R` | `data/re288_2026.rds`, `data/ev_summary_2026.rds`, … |
| 6. Figures | `06_figures.R` | `output/01–06_*.png` |
| 7. Robustness checks (optional) | `07_robustness_checks.R` | `data/robustness_2026.rds` |

Shared constants, model terms and scoring functions are in `R/common.R`. `run_all.R` runs stages 1–6.

---

## 1. Data acquisition

We collected every pitch of the 2026 MLB regular season (March 25 – September 27) from the MLB Stats API using the `sabRmetrics` R package. Each record includes the pitch's tracked flight path, the batter's strike-zone top and bottom, the count, the base-out state, the call, and, new in 2026, whether the call was challenged under the Automated Ball-Strike (ABS) system and whether the challenge overturned it. We joined each game's home-plate umpire from the Stats API boxscore endpoint. The first, parallel version of that request was throttled and silently returned no umpire for about three quarters of games, so the final version requests games one at a time, backs off and retries after failures, and re-requests only games that are still missing. All 2,426 games have an identified home-plate umpire (91 umpires in total).

## 2. Building the dataset

**Sample.** We keep *taken* pitches only: those the batter did not swing at, so the umpire ruled a called strike or a ball (356,013 pitches). We drop a handful of records with impossible counts and pitches missing location, movement or umpire.

**Location at the ABS plane.** The Stats API reports location where the pitch crosses the front of home plate, but ABS judges the pitch at the middle of the plate, 8.5 inches (17/24 ft) further back. We fit each pitch's quadratic trajectory, $x(t) = \tfrac12 a_x t^2 + b_x t + c_x$ (and likewise for $y$ and $z$), solve for the time $t^*$ at which $y(t^*) = 17/24$ ft, and evaluate $x(t^*)$ and $z(t^*)$. Our ABS calls agree with the official challenge rulings on 99.4% of the 7,886 challenged pitches when measured at mid-plate, compared with 84% at the front of the plate. We also compute horizontal break and induced vertical break (inches) from the same fitted trajectory.

**ABS zone.** A pitch is in the 2026 ABS zone if any part of the ball (radius $r = 1.45$ in) touches the zone at mid-plate:

$$\text{in\_zone} = \big(|x| \le w + r\big) \wedge \big(z_{\text{bot}} - r \le z \le z_{\text{top}} + r\big),$$

where $w = 8.5$ in is half the plate width and $z_{\text{bot}}, z_{\text{top}}$ are the batter's zone limits. We also express height relative to the batter's zone, $\tilde z = (z - z_{\text{bot}})/(z_{\text{top}} - z_{\text{bot}})$ (0 = bottom, 1 = top), and compute each pitch's signed distance to the nearest zone border (negative inside the zone).

**The umpire's original call and the miss label.** The recorded call for a challenged pitch is the *final* call, after any ABS overturn. We recover the umpire's original call by reversing overturned calls. The outcome variable is

$$\text{miss}_i = \mathbb 1\{\text{original call}_i \ne \text{ABS call}_i\}.$$

Labeling every taken pitch against the ABS zone, not only challenged ones, is central to the design. Challenges are a selected sample: teams challenge pitches they believe were missed. Overturn rates therefore measure challenge selection as much as umpire accuracy (Figure 2). The league-wide miss rate on all taken pitches is 6.5%.

**Train/test split.** We hold out a random 20% of *games* (485 games, 71,168 pitches) for evaluation and fit all models on the remaining 80%. Splitting by game rather than by pitch keeps pitches from the same game, which share an umpire, a park and conditions, from appearing on both sides of the split. Every model comparison and the challenge-strategy evaluation use only the held-out games.

## 3. Modeling the probability of an umpire miss

We model $P(\text{miss})$ with generalized additive models (GAMs) fit with `mgcv::bam` (binomial family, logit link, fast REML smoothing selection). The league-average model is

$$\operatorname{logit} P(\text{miss}_i) = \beta_0 + f_1(x_i, \tilde z_i) + f_2(\text{HB}_i, \text{IVB}_i) + \beta_{\text{count}(i)} + \beta_{\text{pitcher hand}(i)} \;[+\; \beta_{\text{batter side}(i)}],$$

where $f_1$ is a tensor-product smooth of location (cubic regression splines, $10 \times 10$ basis) and $f_2$ is a tensor-product smooth of pitch movement ($6 \times 6$). Count (12 levels) and pitcher hand enter as fixed effects. The penalized smooths let the data determine how sharply miss probability rises near the zone edge without a parametric shape.

**Umpire-specific model (HGAM).** To capture individual umpires' tendencies we add a hierarchical layer:

$$\ldots + u_{j(i)} + g_{j(i)}(x_i, \tilde z_i), \qquad u_j \sim N(0, \sigma_u^2),$$

where $u_j$ is a random intercept for umpire $j$ (overall accuracy) and $g_j$ is an umpire-specific deviation from the league location surface (`ti(plate_x, norm_z, hp_umpire)`, $6 \times 6$ basis per umpire with a random-effect penalty). Both are shrunk toward the league average, so umpires with few games are pulled toward the mean rather than fit to noise.

**Batter side.** Horizontal location is measured from the catcher's view, so "inside" is on opposite sides of the plate for left- and right-handed batters. We compared three ways of handling this: (a) one location surface plus a batter-side intercept ("pooled"); (b) one model with a separate location surface per batter side; (c) fully separate models for left- and right-handed batters, in which every term and the amount of smoothing can differ. Option (c) predicted best on held-out games (Section 4), so the final pipeline uses separate league-average and umpire-specific models for each batter side. These models produce two probabilities for every pitch: $\hat p^{\text{league}}$ and $\hat p^{\text{ump}}$.

**Called-strike models.** To describe *where* umpires' zones differ from ABS, we also fit, for each batter side, a GAM with the same terms whose outcome is the umpire's original call (strike = 1). Its 50% contour is the effective called zone (Figure 6). A miss model cannot show this, because its outcome flips exactly at the ABS edge.

## 4. Model evaluation

**Metrics.** On held-out games we report log-loss (mean negative log-likelihood, the primary metric because the challenge model uses the probabilities directly), Brier score, AUC (how well the model ranks misses above correct calls) and expected calibration error (the average gap between predicted and observed miss rates across 20 quantile bins). We also report training-set AIC; for the batter-side models we sum the two sides' AIC, which is valid because they are fit to disjoint data.

**Uncertainty.** Pitches within a game are correlated, so we compute 95% intervals for differences in log-loss with a paired bootstrap over held-out *games* (1,000 resamples).

**Results.**

| Model | Log-loss | Brier | AUC | Calib. error |
|---|---|---|---|---|
| Constant miss rate | 0.2392 | 0.0603 | 0.500 | — |
| Pooled league-average GAM | 0.1519 | 0.0458 | 0.924 | 0.0094 |
| Pooled umpire-specific HGAM | 0.1516 | 0.0457 | 0.925 | 0.0081 |
| One GAM, location surface per batter side | 0.1516 | 0.0456 | 0.925 | 0.0093 |
| Separate league-average GAM per batter side | 0.1502 | 0.0456 | 0.926 | 0.0094 |
| Separate umpire-specific HGAM per batter side | **0.1500** | **0.0455** | **0.926** | 0.0088 |

| Comparison | Δ log-loss | 95% CI |
|---|---|---|
| Location surface per side, one model | −0.0004 | (−0.0018, +0.0011) |
| Separate side models (league-average) | −0.0017 | (−0.0033, −0.0005) |
| Umpire terms, pooled models | −0.00035 | (−0.00056, −0.00013) |
| Umpire terms, separate side models | −0.00027 | (−0.00049, −0.00005) |
| Separate side models vs pooled (umpire-specific) | −0.0016 | (−0.0032, −0.0004) |
| Final model vs pooled league-average | −0.0020 | (−0.0036, −0.0008) |

Two findings stand out. First, location relative to the ABS edge explains most of the predictable variation (log-loss falls from 0.239 to 0.152). Second, umpire identity adds a statistically reliable but small improvement, about one sixth of the gain from modeling the two batter sides separately. Almost all of the batter-side gain comes from left-handed batters.

**Do umpire tendencies carry over between batter sides?** For each umpire who worked both sides we compare the random intercepts, and the predicted miss probability on the outside edge at mid-height, between the left- and right-handed models. Across 91 umpires the intercepts correlate at r = 0.50 and outside-edge miss probabilities at r = 0.37: an umpire who is accurate against right-handed batters tends to be accurate against left-handed batters too, but only moderately. Between-umpire spread on the outside edge is about twice as large for right-handed batters (SD 0.039) as for left-handed batters (SD 0.021).

**Where the called zone differs from ABS.** On the 50% contour of the called-strike models (RHP, 0-0 count), umpires call the outside edge about 1 inch wider than ABS against right-handed batters at every height, and the inside edge about 0.4 inch wider. Against left-handed batters both side edges are within about half an inch of ABS, and the upper outside corner is slightly tighter (−0.25 in).

## 5. Run values and optimal challenge strategy

**Run expectancy.** We estimate a 288-state run-expectancy matrix (8 base states × 3 outs × 12 counts) from all 2026 pitches as the mean number of runs scored from that pitch to the end of the half-inning. Plays, including non-pitch events such as steals and pickoffs, are ordered within each half-inning. We use innings 1–8 only, because ninth and extra innings are cut short by walk-offs or begin with an automatic runner.

**Value of a call (count-flip run swing).** For a pitch in state $s$ (base state, outs, count), the value of a call going one way rather than the other is

$$\Delta RE(s) = RE(s \mid \text{ball}) - RE(s \mid \text{strike}),$$

where a ball advances the count or, at three balls, forces a walk (runners advance only when forced; a run scores with the bases loaded), and a strike advances the count or, at two strikes, records an out and resets the count. With the bases empty and no outs, $\Delta RE$ ranges from 0.08 runs (0-1) to 0.62 runs (3-2); across all 288 states the median is 0.25 runs and the maximum 1.9 (full count, bases loaded). The rare negative values in sparse cells are set to 0.

**Challenge rules.** Each team starts with two challenges, keeps a challenge when it succeeds, and may challenge only calls against it: the batting team challenges called strikes and the fielding team challenges called balls. Each taken pitch can therefore be challenged by exactly one team, so a team faces about half of a game's taken pitches. In 2026 that is $T = 73$ of 146 per game (innings 1–9).

**Dynamic program.** Let $V_t(c)$ be the expected runs a team gains from its challenges with $t$ challengeable pitches left and $c$ challenges in hand. With pitch characteristics $(p, \Delta)$ drawn from the empirical distribution of held-out pitches, where $p$ is the model's miss probability:

$$V_t(c) = \mathbb E_{(p,\Delta)}\Big[\max\big\{\underbrace{p\,(\Delta + V_{t-1}(c)) + (1-p)\,V_{t-1}(c-1)}_{\text{challenge}},\; \underbrace{V_{t-1}(c)}_{\text{don't}}\big\}\Big], \qquad V_0(c) = V_t(0) = 0.$$

It follows that a team should challenge if and only if

$$p > p^*(\Delta, t, c) = \frac{\delta V}{\Delta + \delta V}, \qquad \delta V = V_{t-1}(c) - V_{t-1}(c-1),$$

where $\delta V$ is the option value of the challenge at stake. Challenges are more valuable to keep early in the game and when only one remains, so the required probability is highest then and falls as the game progresses and as the stakes $\Delta$ rise (Figure 5).

**Policy evaluation.** We solve the DP separately using $\hat p^{\text{league}}$ and $\hat p^{\text{ump}}$, then simulate 20,000 team-games for each. Pitches are resampled from the held-out games, the DP's challenge rule is applied, and each challenge is scored with the *realized* outcome (whether the umpire actually missed), not the model's probability. This guards against a model that rewards its own overconfidence.

| Policy | DP-predicted runs / team-game | Realized runs / team-game | Challenges used | Realized runs / 162 games |
|---|---|---|---|---|
| League-average model | 0.213 | 0.235 | 2.93 | 38.0 |
| Umpire-specific model | 0.215 | 0.237 | 2.95 | 38.4 |

An optimally used challenge system is worth about 0.24 runs per team per game, or roughly 38 runs over a season (about four wins at 10 runs per win). Scouting the individual umpire adds about 0.4 runs per season, consistent with the small log-loss gain in Section 4.

## 6. Figures (`06_figures.R`)

1. **Umpire archetypes:** each umpire's zone-size bias (called-strike rate minus ABS-strike rate) against their miss rate on borderline pitches (within 2 in of the edge); umpires with 15+ games.
2. **Selection bias in overturn rates:** true miss rate on all taken pitches vs ABS overturn rate on challenged pitches.
3. **Where umpire scouting matters:** between-umpire standard deviation of predicted miss probability across the zone, by batter side (RHP, 0-0 count, average movement).
4. **Count bias:** false-strike and false-ball rates on borderline pitches by count.
5. **Challenge threshold frontier:** $p^*$ as a function of $\Delta RE$ for three game/challenge states.
6. **Effective called zone by batter side:** 50% contour of the called-strike models against the ABS zone.

## 7. Robustness checks (`07_robustness_checks.R`)

All checks use the same held-out games and compare against the pooled league-average GAM.

- **Handedness.** Separate movement surfaces per batter/pitcher-hand matchup fit worse on held-out games. Separate location surfaces by matchup or by batter side help little within a single model; fully separate side models (Section 3) help most. *Mirroring* coordinates (horizontal location flipped so positive means inside for every batter; horizontal break flipped so positive means arm-side) fits worse than raw plate coordinates. This suggests part of the left/right asymmetry in umpiring is tied to the plate (for example, the umpire's and catcher's setup, or the majority of right-handed pitchers) rather than to the batter.
- **Model family.** Gradient-boosted trees (XGBoost; given raw height, zone limits and edge distance as additional features) reach a held-out log-loss of about 0.138 against 0.152 for the pooled GAM, with better calibration; a random forest is next. Adding umpire identity helps little in any model family. We keep the GAM framework for its interpretable smooth surfaces and principled umpire shrinkage, and note that feeding better-calibrated probabilities into the challenge model is a natural extension.

## Limitations to note in the paper

- The DP treats pitches as independent draws with a fixed horizon. It ignores game score and inning leverage (run expectancy, not win probability), extra innings, and the correlation between consecutive pitches.
- $\Delta RE$ is taken from league-average run expectancy, not adjusted for batter, pitcher or park.
- The ABS zone is reconstructed from tracking data. It matches official rulings on 99.4% of challenges, so a small number of labels are wrong.
- The umpire models describe 2026 only; how stable umpire tendencies are across seasons is untested.
