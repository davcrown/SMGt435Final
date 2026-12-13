# Methods

Dec 13, 2026 · @David

## Data

Our sample is the 2026 MLB regular season. We downloaded every pitch thrown between March 25 and September 27, 2026 from the MLB Stats API using the `sabRmetrics` R package (2,429 games; 3 games have no pitch-level records). Each pitch record includes the pitch's tracked flight path, the batter's strike-zone top and bottom, the count, outs and base runners, the game date, and the call. New in 2026, each record also shows whether the call was challenged under the Automated Ball-Strike (ABS) system, which team challenged, and whether the challenge overturned it.

We identified each game's home-plate umpire from the Stats API boxscore endpoint, requesting games one at a time with retries. Every game with pitch data has an identified home-plate umpire.

We keep pitches recorded as a called strike or a ball: those the batter did not swing at, which receive an umpire's ball-strike judgment. We exclude pitches recorded as balls in the dirt (14,883), hit-by-pitches (2,117) and pitchouts (39). This leaves 356,316 pitches. We then drop 303 records with impossible counts (for example 0-3) or missing location, movement, strike-zone limits or umpire. The final sample is 356,013 pitches from 2,426 games, judged by 91 home-plate umpires. Below, "taken pitches" means this sample.

## Pitch location and the ABS zone

We measure each pitch where ABS judges it: at the middle of home plate, 17/24 ft (8.5 in) in front of the plate's back tip. The Stats API reports location where the pitch crosses the front of the plate, at 17/12 ft. On the 7,886 challenged pitches, the final call is the official ABS ruling. Our zone calls agree with 99.4% of those rulings when location is measured at mid-plate, but with only 83.9% when it is measured at the front of the plate.

To re-measure location, we use the constant-acceleration (quadratic) trajectory that `sabRmetrics::get_quadratic_coef` fits to each pitch's tracking data, in feet and seconds:

```latex
x(t) = \tfrac{1}{2} a_x t^2 + b_x t + c_x, \qquad y(t) = \tfrac{1}{2} a_y t^2 + b_y t + c_y, \qquad z(t) = \tfrac{1}{2} a_z t^2 + b_z t + c_z
```

We solve y(t\*) = 17/24 ft for the first time t\* at which the pitch reaches mid-plate, and take the pitch's horizontal location x = x(t\*) and height z = z(t\*). Horizontal location is measured from the catcher's view, so the inside edge is negative x for right-handed batters and positive x for left-handed batters. We compute horizontal break (HB) and induced vertical break (IVB), in inches, from the same trajectory with `sabRmetrics::get_trackman_metrics`.

A pitch is in the 2026 ABS zone if any part of the ball touches the zone at mid-plate. With ball radius r = 1.45 in, half plate width w = 8.5 in, and the batter's zone limits z\_bot and z\_top as reported by the Stats API:

```latex
\text{ABS}(x, z) = \big(|x| \le w + r\big) \;\wedge\; \big(z_{\text{bot}} - r \le z \le z_{\text{top}} + r\big)
```

Because batters' zones differ in height, we also express height relative to the batter's zone:

```latex
\tilde z = \frac{z - z_{\text{bot}}}{z_{\text{top}} - z_{\text{bot}}}
```

Here 0 is the bottom of the zone and 1 the top. We also compute each pitch's signed distance to the ABS border (the zone enlarged by the ball radius), negative inside the zone, and call a pitch *borderline* when it lies within 2 inches of the border.

## The umpire's call, misses and who may challenge

For a challenged pitch, the recorded call is the final call, after any overturn. We recover the umpire's original call C\_i (strike or ball) by reversing every overturned call (4,427 of the 7,886 challenges, 56.1%). An umpire miss is an original call that disagrees with the ABS zone:

```latex
\text{miss}_i = \mathbb{1}\{C_i \neq \text{ABS}(x_i, z_i)\}
```

6.5% of taken pitches are misses. We label every taken pitch against the ABS zone, not only the challenged ones. Challenges are a selected sample: teams challenge pitches they already believe were missed, so overturn rates are far higher than miss rates, and with about 90 challenges per umpire a season they are a noisy measure of any one umpire's accuracy. Labeling every taken pitch avoids both problems.

A team may challenge only calls against it: the batting team challenges called strikes and the fielding team challenges called balls. Every taken pitch can therefore be challenged by exactly one team, which we record from the half-inning and the game's home and away teams. In the data every challenge of a called strike was made by the batting team and every challenge of a called ball by the fielding team.

## Training and test games

We split the season by date. Models are fit on games before July 29, 2026, the first two thirds of the season's games (1,609 games, 236,161 pitches), and every evaluation uses the 817 games from July 29 on (119,852 pitches). A team scouting an umpire before a game can know only that umpire's earlier games, and a date split preserves that: no information from a test game, or from any later game, enters the models. All 91 umpires worked games against both left- and right-handed batters in the training period (at least 352 training pitches each).

## Modeling the umpire's call

We model the probability that the umpire calls a strike, P(C\_i = strike), with generalized additive models (GAMs). We model the call rather than the miss because the call's probability changes smoothly with location, while the miss probability jumps at the ABS border, where the label flips; the miss probability follows directly from the call model (inside the ABS zone a miss is a ball call). The call model is also what the challenge analysis needs: how likely this umpire was to make the call the team saw, at each place the pitch might have been.

All models are fit with `mgcv::bam` in R, with a binomial family, logit link, smoothing parameters chosen by fast REML, and covariate discretization (`discrete = TRUE`) to make the umpire-specific fits feasible.

**League-average model.** For pitch i:

```latex
\operatorname{logit} P(C_i = \text{strike}) = \beta_0 + f_1(x_i, \tilde z_i) + f_2(\text{HB}_i, \text{IVB}_i) + \beta_{\text{count}(i)} + \beta_{\text{pitcher hand}(i)}
```

Here f1 is a tensor-product smooth of location (cubic regression splines, a 10 × 10 basis) and f2 is a tensor-product smooth of movement (6 × 6). The count (12 levels) and the pitcher's throwing hand enter as fixed effects.

**Umpire-specific model.** To capture individual umpires' zones, we add a hierarchical layer, giving a hierarchical GAM (HGAM):

```latex
\ldots + u_{j(i)} + g_{j(i)}(x_i, \tilde z_i), \qquad u_j \sim N(0, \sigma_u^2)
```

The random intercept u\_j captures umpire j's overall tendency to call strikes. The smooth g\_j is umpire j's deviation from the league location surface, fit as a tensor-product interaction between location (6 × 6 cubic regression basis) and a random-effect basis for umpire. Both terms are penalized toward zero, so umpires with few games are pulled toward the league average rather than fit to noise.

In both models, location enters only through terms that do not interact with movement, count or pitcher hand. A pitch's log-odds at any location is therefore a location surface plus a pitch-specific constant, which the challenge computation below uses.

**Batter side.** Because the inside edge lies on opposite sides of the plate for left- and right-handed batters, we compared three league-average specifications: one location surface for all batters with a batter-side intercept; one model with a separate location surface for each batter side; and fully separate models for left- and right-handed batters, in which every term and the amount of smoothing can differ. Fully separate models predicted the call best on test games (log-loss 0.1403, against 0.1412 for one surface and 0.1407 for a surface per side; difference from one surface −0.0009, 95% CI −0.0012 to −0.0006). All further analyses use separate league-average and umpire-specific models for each batter side.

## Model evaluation

We compare models on the test games. The primary metric is the log-loss of the predicted call, because the challenge analysis uses the predicted probabilities directly. We also report the Brier score, AUC (Mann-Whitney), expected calibration error (the gap between predicted and observed strike rates within 20 quantile bins of the prediction, weighted by bin size), and training-set AIC (summed across the two batter-side models, which are fit to disjoint data). As a baseline we use a constant equal to the training-set strike rate. We also score the implied miss probabilities against observed misses.

Pitches within a game are correlated, so we measure uncertainty at the game level. For each comparison we compute the difference in mean test log-loss between two models and a 95% percentile interval from a paired bootstrap over test games (1,000 resamples, seed 2026), recomputing the pitch-weighted difference in each resample. We repeat the umpire comparison on borderline pitches only, where challenge decisions are made.

We also describe umpires' zones. For each umpire we take the random intercept u\_j from the left- and right-handed umpire-specific models, and the predicted strike probability on the outside ABS border (x = ±(w + r)) at mid-height (z̃ = 0.5), and correlate each across umpires between the two sides. To measure how far the called zone sits from the ABS side edges, we evaluate each side's league-average model along horizontal lines at z̃ = 0.25, 0.5 and 0.75 on a 0.002-ft grid, take the outermost locations with predicted strike probability of at least 0.5, and report their distance from the ABS border in inches. These profiles, the challenge maps and the figure surfaces are evaluated at reference conditions: a right-handed pitcher, a 0-0 count, and HB and IVB at their means over all taken pitches.

## Which pitches to challenge

### What a team knows

A team deciding whether to challenge sees the umpire's call C\_i but not the tracked location. We model its view of the pitch as the true location plus independent normal error in each direction:

```latex
\hat x_i = x_i + \sigma \varepsilon_{x,i}, \qquad \hat z_i = z_i + \sigma \varepsilon_{z,i}, \qquad \varepsilon \sim N(0, 1)
```

where σ, in inches, is the team's perception error. The team also knows the batter's zone limits, the count, the pitcher's hand, the pitch's movement and, before the game, the umpire. Without perception error the problem is trivial: the tracked location and the call together determine whether the call was a miss.

Given what it saw, the team's probability that a challenge succeeds is the posterior probability that the pitch's true location is on the other side of the ABS border from the call:

```latex
P_I(\text{overturn}_i) = \frac{\sum_k \mathbb{1}\{\text{ABS}(x_k, z_k) \neq C_i\}\; \pi(x_k, \tilde z_k)\; P_I(C_i \mid x_k, \tilde z_k, w_i)\; \phi_\sigma(\hat x_i - x_k,\, \hat z_i - z_k)}{\sum_k \pi(x_k, \tilde z_k)\; P_I(C_i \mid x_k, \tilde z_k, w_i)\; \phi_\sigma(\hat x_i - x_k,\, \hat z_i - z_k)}
```

The sum runs over candidate true locations k near the seen location. π is the distribution of where taken pitches cross the plate, φ\_σ is the bivariate normal density of the perception error, and w\_i are the pitch's other covariates. P\_I(C\_i | ·) is the probability that the umpire makes the observed call at that location, under information set I: the league-average model or the umpire-specific model. The two information sets differ only in this term. An umpire who calls strikes well off the plate makes a strike call on a pitch seen near the edge more likely to be a miss; an umpire with a tight zone makes it less likely.

**Computation.** Candidate locations form a 41 × 41 lattice (spacing 0.175σ) spanning ±3.5σ around the seen location in each direction. We evaluate each model's location surface, at reference conditions, on a grid of true locations (0.02 ft horizontally, 0.02 in normalized height) for each umpire and batter side, and interpolate bilinearly. Because location is additive with the other terms, a pitch's log-odds at a candidate location is the reference surface there plus the difference between the pitch's own predicted log-odds and the reference prediction at the zone center. The prior π is a two-dimensional kernel density estimate (`MASS::kde2d`) of horizontal location and normalized height for 50,000 training pitches per batter side. When the seen location is more than 5σ from the ABS border, no candidate crosses the border and the probability is exactly 0 or 1. Perception errors are drawn once per test pitch (seed 2026) and scaled by each σ, so all comparisons use the same draws.

### Challenge policies

A policy challenges a call against the team when P\_I(overturn) ≥ τ. We apply each policy to every test team-game in real pitch order, under the 2026 rule: each team starts with two challenges and keeps a challenge that succeeds, and once it has none left it cannot challenge again. Each challenge is scored with whether the umpire actually missed, not with the model's probability, so a model gains nothing from overconfident predictions. We do not model extra innings or a team's choice to save a challenge for a later, higher-stakes moment.

### Matched-usage comparison

A higher threshold means fewer, safer challenges, so success rates are compared at equal usage. For each information set we choose τ so that the policy uses a target number of challenges per team-game, interpolating linearly between neighboring thresholds on a grid of step 0.005. Usage rises as the threshold falls until, at very low thresholds, teams use up their challenges on long shots; we use the highest threshold that reaches the target. The targets are teams' real usage in the test games (1.72 challenges per team-game) and 2. At each target we report challenges overturned per team-game and the success rate, overall and separately for called strikes (the batting team's challenges) and called balls (the fielding team's).

The main comparison is the umpire-specific policy against the league-average policy at the same usage. We also compare the league-average policy with teams' real challenges. For both we report the difference in correct challenges per team-game and in success rate, with 95% percentile intervals from 1,000 bootstrap resamples of test games.

### Perception error

σ is not observed, so we report results for σ = 0.5, 1, 1.5, 2, 3 and 4 inches. As the headline value we use the σ at which the league-average policy, at teams' real usage, matches teams' real success rate (56.9% in the test games), found by linear interpolation across the grid: σ\* = 2.53 in. This calibrates the model to teams' actual performance, under the assumption that teams act on roughly league-average knowledge of the zone.

### Where to challenge

To show which pitches to challenge, we compute P(overturn) over a grid of seen locations at reference conditions and the average zone limits, separately for called strikes and called balls and for each batter side, at σ\*. We draw the challenge boundary at the threshold that gives real usage, for the league-average model and for the two umpires whose called zone near the ABS border (within 2 inches) is widest and tightest.

### Extreme-zone umpires

Umpire-specific information can matter only where an umpire's zone departs from the league's, so we test whether its value is concentrated among umpires with the most unusual zones. We measure each umpire's zone extremity from the umpire-specific models, which use training games only. At reference conditions and the average zone limits, we take every location within 2 inches of the ABS border and compute the difference between the umpire's and the league's predicted strike probability. Extremity is the mean absolute difference, and zone size is the mean signed difference (positive when the umpire calls more strikes than the league), each averaged over the two batter sides. Zone size agrees closely with each umpire's raw training-game called-strike rate minus ABS strike rate on borderline pitches (r = 0.86).

We replay both policies in the test games at the thresholds that match teams' real usage overall, attribute each team-game to its home-plate umpire, and compare the policies within groups of games: the 20% of umpires with the most extreme zones, the middle 60% and the least extreme 20%; and separately the 20% with the widest and the tightest zones. Within each group we report correct challenges and challenges used per team-game and the success rate, with 95% intervals from 1,000 bootstrap resamples of the group's games. Because the thresholds are set for the whole season, the umpire-specific policy can move challenges between games as well as choose different pitches within a game. To test for a trend, we regress each game's gain in correct challenges per team-game on its umpire's extremity, in percentage points, and bootstrap games for the slope's interval. We report these results at every perception error on the grid.

## Software and reproducibility

All analyses were run in R 4.6.2 with `sabRmetrics`, `mgcv`, `MASS`, `dplyr`, `tidyr` and `ggplot2`. Every random step (the prior's subsample, the perception errors and the bootstrap) uses seed 2026. Scripts `01`–`07` reproduce every number and figure in the paper. The run-value extension is `extensions/challenge_run_value.R`.

## Assumptions and limitations

- Perception error is modeled as one σ for every team, pitch and direction, independent across pitches. Real perception likely differs by location, pitch type, camera angle and who initiates the challenge (batter, pitcher or catcher).
- Calibrating σ to teams' real success assumes teams use league-average knowledge. If teams already scout umpires, σ\* is slightly overstated.
- The challenge probabilities are close to calibrated overall, but somewhat overconfident between about 0.3 and 0.6 for called balls, the range where most challenge decisions fall.
- The policies are myopic: they use one threshold for the whole game and ignore the score, inning and count, and the option value of saving a challenge.
- The ABS zone is reconstructed from tracking data and the Stats API zone limits. It matches official rulings on 99.4% of challenges, so a small share of labels are wrong.
- Balls in the dirt are excluded. Teams would not challenge them, and including them would lower the overall miss rate slightly.
- The umpire models use one season, with training games through July 28. How stable umpire tendencies are across seasons is untested.

## Future work: the run value of a challenge

How much a well-chosen challenge is worth depends on the game state. As a preliminary extension, we value each call by its count-flip run swing, ΔRE(s) = RE(s | ball) − RE(s | strike), from a 288-state run-expectancy matrix (8 base states × 3 outs × 12 counts) estimated from all 2026 pitches in innings 1–8. A backward-induction program over a team's two challenges and the T = 73 challengeable pitches in an average game gives a run-aware threshold, p\* = δV / (ΔRE + δV), where δV is the option value of the challenge at stake. Applied to the call-aware probabilities at σ\*, an optimally used challenge system is worth about 0.22 runs per team-game (about 35 runs over 162 games), and umpire-specific information adds nothing measurable. The program predicts 0.26 runs, more than the 0.22 realized, which suggests the challenge probabilities are somewhat overconfident in the middle of their range. These figures treat pitches as independent, ignore win probability and use noisy run-expectancy cells, so we treat them as indicative only.
