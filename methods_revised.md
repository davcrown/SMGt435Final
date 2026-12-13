# Methods

Dec 13, 2026 · @David

## Data

Our sample is the 2026 MLB regular season. We downloaded every pitch thrown between March 25 and September 27, 2026 from the MLB Stats API using the `sabRmetrics` R package (2,429 games; 3 games have no pitch-level records). Each pitch record includes the pitch's tracked flight path, the batter's strike-zone top and bottom, the count, outs and base runners, and the call. New in 2026, each record also shows whether the call was challenged under the Automated Ball-Strike (ABS) system and whether the challenge overturned it.

We identified each game's home-plate umpire from the Stats API boxscore endpoint, requesting games one at a time with retries. Every game with pitch data has an identified home-plate umpire.

We keep pitches recorded as a called strike or a ball: those the batter did not swing at, which receive an umpire's ball-strike judgment. We exclude pitches recorded as balls in the dirt (14,883), hit-by-pitches (2,117) and pitchouts (39). This leaves 356,316 pitches. We then drop 303 records with impossible counts (for example 0-3) or missing location, movement, strike-zone limits or umpire. The final sample is 356,013 pitches from 2,426 games, judged by 91 home-plate umpires. Below, "taken pitches" means this sample.

## Pitch location and the ABS zone

We measure each pitch where ABS judges it: at the middle of home plate, 17/24 ft (8.5 in) in front of the plate's back tip. The Stats API reports location where the pitch crosses the front of the plate, at 17/12 ft, which is 8.5 inches closer to the pitcher. On the 7,886 challenged pitches, the final call is the official ABS ruling. Our zone calls agree with 99.4% of those rulings when location is measured at mid-plate, but with only 83.9% when it is measured at the front of the plate.

To re-measure location, we use the constant-acceleration (quadratic) trajectory that `sabRmetrics::get_quadratic_coef` fits to each pitch's Stats API tracking data, in feet and seconds:

```latex
x(t) = \tfrac{1}{2} a_x t^2 + b_x t + c_x, \qquad y(t) = \tfrac{1}{2} a_y t^2 + b_y t + c_y, \qquad z(t) = \tfrac{1}{2} a_z t^2 + b_z t + c_z
```

We solve y(t\*) = 17/24 ft for the first time t\* at which the pitch reaches mid-plate, and take the pitch's horizontal location x = x(t\*) and height z = z(t\*). Horizontal location is measured from the catcher's view, so the inside edge is negative x for right-handed batters and positive x for left-handed batters. We compute horizontal break (HB) and induced vertical break (IVB), in inches, from the same trajectory with `sabRmetrics::get_trackman_metrics`.

A pitch is in the 2026 ABS zone if any part of the ball touches the zone at mid-plate. With ball radius r = 1.45 in, half plate width w = 8.5 in, and the batter's zone limits z\_bot and z\_top as reported by the Stats API:

```latex
\text{in\_zone} = \big(|x| \le w + r\big) \;\wedge\; \big(z_{\text{bot}} - r \le z \le z_{\text{top}} + r\big)
```

Because batters' zones differ in height, we also express height relative to the batter's zone:

```latex
\tilde z = \frac{z - z_{\text{bot}}}{z_{\text{top}} - z_{\text{bot}}}
```

Here 0 is the bottom of the zone and 1 the top. For descriptive analyses we also compute each pitch's signed distance to the nearest ABS border (the zone enlarged by the ball radius), negative inside the zone. We call a pitch *borderline* when it lies within 2 inches of that border.

## Outcome: umpire misses

Our outcome is whether the umpire's original call on a taken pitch disagreed with the ABS zone. For a challenged pitch, the recorded call is the final call, after any overturn. We recover the umpire's original call by reversing every overturned call (4,427 of the 7,886 challenges, 56.1%), then define

```latex
\text{miss}_i = \mathbb{1}\{\text{original call}_i \neq \text{ABS call}_i\}
```

where the ABS call is in\_zone. 6.5% of taken pitches are misses (6.3% for left-handed batters, 6.6% for right-handed batters).

We label every taken pitch against the ABS zone, not only the challenged ones. Challenges are a selected sample: teams challenge pitches they already believe were missed. An umpire's overturn rate therefore reflects how teams choose challenges as much as how accurate the umpire is. Labeling all 356,013 taken pitches measures accuracy directly and avoids this selection.

We split the data by game. A random 20% of games (485 games, 71,168 pitches; seed 2026) is held out, and every miss model is fit on the remaining 80%. Pitches in the same game share an umpire, ballpark and conditions, so a pitch-level split would let information leak between training and test data. All model comparisons and the evaluation of challenge strategies use only the held-out games.

## Modeling the probability of a miss

We model the probability of a miss with generalized additive models (GAMs). All models are fit with `mgcv::bam` in R, with a binomial family, logit link, smoothing parameters chosen by fast REML, and covariate discretization (`discrete = TRUE`) to make the umpire-specific fits feasible.

**League-average model.** For pitch i:

```latex
\operatorname{logit} P(\text{miss}_i) = \beta_0 + f_1(x_i, \tilde z_i) + f_2(\text{HB}_i, \text{IVB}_i) + \beta_{\text{count}(i)} + \beta_{\text{pitcher hand}(i)}
```

Here f1 is a tensor-product smooth of location (cubic regression splines, a 10 × 10 basis) and f2 is a tensor-product smooth of movement (6 × 6). The count (12 levels) and the pitcher's throwing hand enter as fixed effects. Penalized smooths let the data set how sharply miss probability rises near the zone edge, without assuming a functional form. The model does not use the call itself; we return to this point under the challenge strategy.

**Umpire-specific model.** To capture individual umpires' tendencies, we add a hierarchical layer, giving a hierarchical GAM (HGAM):

```latex
\ldots + u_{j(i)} + g_{j(i)}(x_i, \tilde z_i), \qquad u_j \sim N(0, \sigma_u^2)
```

The random intercept u\_j captures umpire j's overall accuracy. The smooth g\_j is umpire j's deviation from the league location surface, fit as a tensor-product interaction between location (6 × 6 cubic regression basis) and a random-effect basis for umpire. Both terms are penalized toward zero, so umpires with few games are pulled toward the league average rather than fit to noise.

**Batter side.** Because the inside edge lies on opposite sides of the plate for left- and right-handed batters, we compared three specifications:

1. one location surface for all batters, plus a batter-side intercept;
2. one model with a separate location surface for each batter side, plus a batter-side intercept;
3. fully separate models for left- and right-handed batters, in which every term and the amount of smoothing can differ.

The third specification predicted best on held-out games (log-loss 0.1502, against 0.1519 for the first and 0.1516 for the second), so all downstream analyses use separate league-average and umpire-specific models for each batter side. All 91 umpires worked games against batters of both sides. Together the models give every pitch two miss probabilities, a league-average one and an umpire-specific one.

**Called-strike models.** To describe where umpires' zones differ from ABS, we also fit, for each batter side, a GAM with the same terms as the league-average model whose outcome is the umpire's original call (strike = 1). Its 50% contour traces the effective called zone. A miss model cannot show this, because its outcome flips exactly at the ABS edge.

## Model evaluation

We compare models on the held-out games, with log-loss as the primary metric because the challenge model uses the predicted probabilities directly. As a baseline we use a constant equal to the training-set miss rate. We also report:

- **Brier score:** mean squared error of the predicted probabilities.
- **AUC:** how well the model ranks misses above correct calls (0.5 = chance, 1 = perfect), computed from the Mann-Whitney statistic.
- **Expected calibration error:** the gap between predicted and observed miss rates within each of 20 quantile bins of the prediction, averaged with weights proportional to bin size.
- **AIC on the training data.** For the separate batter-side models we sum the two models' AIC, which is valid because they are fit to disjoint data.

Pitches within a game are correlated, so we measure uncertainty at the game level. For each comparison we compute the difference in mean held-out log-loss between two models and a 95% percentile interval from a paired bootstrap over held-out games (1,000 resamples, seed 2026). Each resample draws games with replacement and recomputes the pitch-weighted difference.

We also check whether an umpire's tendencies carry over between batter sides. For each of the 91 umpires we take the random intercept u\_j from the left- and right-handed umpire-specific models, and the predicted miss probability on the outside ABS border (x = ±(w + r)) at mid-height (z̃ = 0.5). We correlate each quantity across umpires between the two sides and compare its between-umpire standard deviation.

To measure how far the called zone sits from the ABS side edges, we evaluate each side's called-strike model along horizontal lines at z̃ = 0.25, 0.5 and 0.75, on a grid of 0.002 ft. On each line we take the outermost locations where the predicted strike probability is at least 0.5, and report their distance from the ABS border in inches, positive when the called zone is wider.

All profiles (the outside-edge probabilities, the called-zone edges and the figure surfaces) are evaluated at fixed reference conditions: a right-handed pitcher, a 0-0 count, and HB and IVB at their means over all taken pitches.

## Run value of a call

We value each call by how much it changes the batting team's expected runs, using a 288-state run-expectancy matrix built from 2026 data. A state s combines the base state before the pitch (8 configurations), outs (0–2) and count (12). RE(s) is the mean number of runs scored from the start of a pitch in state s to the end of the half-inning, including runs scored on that pitch. We estimate it from all 2026 pitches in innings 1–8, including pitches the batter swung at and pitches in held-out games; this matrix does not use the miss label. Plays within each half-inning are ordered, including non-pitch events such as steals and pickoffs, so that runs are credited to the correct state. We exclude the ninth and later innings because they are cut short by walk-offs or begin with an automatic runner on second base. Cell sizes range from 9 to 40,579 pitches (median 658).

The value of a call going one way rather than the other is the count-flip run swing:

```latex
\Delta RE(s) = RE(s \mid \text{ball}) - RE(s \mid \text{strike})
```

A ball advances the count. With three balls it forces a walk: runners advance only when forced, a run scores when the bases are loaded, and RE(s | ball) is that run plus the run expectancy of the new base state at 0-0. A strike advances the count; with two strikes it records an out and resets the count, and a third out ends the half-inning (RE = 0). We ignore dropped third strikes. With the bases empty and no outs, ΔRE ranges from 0.08 runs at 0-1 to 0.62 runs at 3-2. Across all 288 states the median is 0.25 runs and the maximum is 1.89 runs (bases loaded, one out, full count).

Eight states have negative raw estimates, between −0.02 and −0.88 runs. All involve a runner on third and a count with at most one strike, where cells are thin (as few as 9 pitches). A ball cannot truly cost the batting team runs, so we set these eight values to zero.

## Optimal challenge strategy

We find each team's optimal challenge rule by backward induction, then score it on real held-out pitches.

**Rules.** Each team starts a game with two challenges and keeps a challenge that succeeds. A team may challenge only calls against it: the batting team challenges called strikes and the fielding team challenges called balls. Every taken pitch can therefore be challenged by exactly one team, so each team faces about half of a game's taken pitches. In 2026 games averaged 145.3 taken pitches in innings 1–9, so we set the horizon to T = 73 challengeable pitches per team. We do not model extra innings.

**Dynamic program.** Let V\_t(c) be the expected runs a team gains from its challenges with t challengeable pitches left and c challenges in hand. Each pitch carries a model miss probability p and a run swing Δ = ΔRE(s). We treat pitches as independent draws of (p, Δ) from their empirical joint distribution on held-out pitches. Then

```latex
V_t(c) = \mathbb{E}_{(p,\Delta)}\Big[\max\big\{\, p\,(\Delta + V_{t-1}(c)) + (1-p)\,V_{t-1}(c-1),\; V_{t-1}(c) \,\big\}\Big], \qquad V_0(c) = V_t(0) = 0
```

The first term is the value of challenging: with probability p the call is overturned, the team gains Δ and keeps the challenge; otherwise it loses the challenge. The second term is the value of not challenging. It follows that a team should challenge if and only if

```latex
p > p^{*}(\Delta, t, c) = \frac{\delta V}{\Delta + \delta V}, \qquad \delta V = V_{t-1}(c) - V_{t-1}(c-1)
```

Here δV is the option value of the challenge at stake. In our solution δV is larger with one challenge left than with two, and it shrinks as the game nears its end. The threshold is therefore highest early in the game and when only one challenge remains, and it falls as the stakes Δ rise.

The probability p comes from the miss model, which uses the pitch's tracked location, movement, count and pitcher hand, but not the call. It is the probability that a call at that location is a miss, before the team knows which way the umpire ruled. Because tracked location determines the ABS call almost exactly, a team that knew both the exact location and the call would know the outcome. We therefore interpret p as the belief of a team that cannot see the precise location, and we do not condition it on the call.

**Policy evaluation.** We solve the program twice, once with league-average and once with umpire-specific miss probabilities. For each solution we simulate 20,000 team-games (seed 2026). At each of the T pitches, each simulated team draws one held-out pitch with replacement and challenges it if the rule above says to, given the pitches and challenges it has left. Each challenge is scored with the realized outcome, whether the umpire actually missed, rather than with the model's probability. Scoring against realized outcomes means a model gains nothing from overconfident predictions. The program is solved and evaluated on the same held-out pitches, but the miss models never saw them. We report the value the program predicts, the realized runs per team-game, challenges used, and realized runs over a 162-game season.

## Robustness checks

We tested the miss model against alternative handedness specifications and other model families. Each alternative is fit on the training games and compared with the pooled league-average GAM (specification 1 above) on the same held-out games, using the same game-bootstrap intervals.

- **Movement by matchup:** a separate movement surface for each of the four batter-side and pitcher-hand combinations, with a matchup intercept.
- **Location by matchup:** a separate location surface for each of the four matchups, with a matchup intercept.
- **Mirrored coordinates:** horizontal location flipped so that positive means inside for every batter. We fit this in three versions: alone; with an added penalized surface for left-handed batters' deviation from right-handed batters; and with horizontal break also flipped so that positive means arm-side for every pitcher.
- **Other model families:**
  - logistic regression on a natural spline of edge distance (8 degrees of freedom), interacted with the nearest edge (side, top or bottom);
  - the same model with a random intercept per umpire (`lme4::glmer`);
  - the GAM with only a per-umpire random intercept;
  - a random forest (`ranger`, 500 trees, minimum node size 50);
  - gradient-boosted trees (`xgboost`, learning rate 0.05, depth 6), with and without the umpire's ID as a numeric feature, and with mirrored coordinates.

  The tree models take location, raw height, zone limits, edge distance, movement, balls, strikes and handedness as inputs. XGBoost is early-stopped on 15% of the training games, never the test games.

We keep the GAM framework as the primary model for its interpretable location surfaces and its principled shrinkage of umpire effects. The comparison shows how much predictive accuracy that choice gives up.

## Software and reproducibility

All analyses were run in R 4.6.2 with `sabRmetrics`, `mgcv`, `dplyr`, `tidyr`, `lme4`, `ranger`, `xgboost` and `ggplot2`. Every random step (the train/test split, the bootstrap, XGBoost's validation split and the policy simulation) uses seed 2026. Scripts `01`–`06` reproduce every number and figure in the paper, and script `07` reproduces the robustness checks.

## Assumptions and limitations

- The miss probability that drives the challenge rule does not condition on the call, so the policy treats a correctly called pitch and a missed pitch at the same location alike (see the challenge strategy section).
- The dynamic program treats pitches as independent draws with a fixed horizon of 73. It ignores the score, inning and leverage (it values runs, not wins), extra innings, and the correlation between consecutive pitches. It also pools called strikes and called balls, although a team faces only one kind at a time.
- ΔRE comes from league-average run expectancy, not adjusted for batter, pitcher or park. Eight noisy states are clipped to zero.
- The ABS zone is reconstructed from tracking data and the Stats API zone limits. It matches official rulings on 99.4% of challenges, so a small share of labels are wrong.
- Balls in the dirt are excluded. Because umpires almost never miss them, including them would lower the overall miss rate slightly.
- The umpire models describe 2026 only. How stable umpire tendencies are across seasons is untested.
