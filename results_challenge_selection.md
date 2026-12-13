# Results

Dec 13, 2026 · @David

The descriptive results on umpire accuracy (Figures 1, 2 and 4) use the full season. All other results use the 817 test games (July 29 on: 119,852 taken pitches, 1,634 team-games). Intervals are 95% game-bootstrap percentile intervals unless stated otherwise.

## Umpire misses in the test games

Umpires missed 6.5% of taken pitches in the test games. Misses are concentrated at the edge of the zone: 22.3% of taken pitches are borderline (within 2 inches of the ABS border), but they account for 88.3% of misses, and umpires miss 25.7% of borderline pitches. Misses split roughly evenly by direction: 56.0% are strikes called on pitches outside the ABS zone, and 44.0% are balls called on pitches inside it.

Teams challenged 2,817 calls in the test games, 1.72 per team-game, and 1,604 (56.9%) were overturned. Teams' success differs by who challenges. The batting team, challenging called strikes, won 60.7% of its challenges. The fielding team, challenging called balls, won 54.2%. Called strikes made up 42.2% of challenges.

## Umpire accuracy across the season

### Umpire tendencies

Figure 1 places each of the 87 umpires who worked at least 15 games (15 to 33 games each) by zone bias and borderline accuracy over the full season. Zone bias is the umpire's called-strike rate minus the ABS strike rate on the same pitches. Most umpires call a wider zone than ABS: 75% have a positive bias, which ranges from −1.5 percentage points (Willie Traynor) to +2.9 (Rob Drake), with a median of +0.5. Borderline miss rates range from 20.7% (Mark Ripperger) to 29.9% (Bruce Dreckman), a standard deviation of 2.1 points around a mean of 25.6%.

The two measures are related. Umpires with wider zones miss more borderline pitches (r = 0.34), and the umpires with the widest zones, among them Rob Drake, Ron Kulpa and Doug Eddings, are all at or above the average miss rate. Umpires with tight zones are not correspondingly less accurate: the most accurate umpires on borderline pitches have biases close to zero.

### Overturn rates as a measure of accuracy

Each umpire faced between 46 and 136 challenges over the season (median 90). Their overturn rates range from 36.5% to 70.7%, while their miss rates on all taken pitches range only from 5.0% to 7.8% (Figure 2). The two are strongly correlated across umpires (r = 0.66, 95% CI 0.52 to 0.76): each additional percentage point of miss rate goes with 6.6 more points of overturn rate.

Miss rate explains 43% of the variation in overturn rates. The rest is about what sampling error alone would produce. After removing the fitted relationship, overturn rates vary by 5.1 percentage points (residual standard deviation). With each umpire's number of challenges and overturn rate, binomial sampling alone would give 5.3 points. At the level of a season's umpire rankings, we find no sign that teams' selection of challenges distorts overturn rates beyond chance. Instead, overturn rates are a noisy, roughly unbiased signal of accuracy, too noisy to rank individual umpires. Tyler Jones, for example, has the fourth-lowest miss rate among these umpires (5.4%) but an overturn rate of 60.7%, above the 55.6% average. Selection still matters for the level of the overturn rate: 56.1% of challenges are overturned, against a 6.5% miss rate on all taken pitches. This is why our umpire models use every taken pitch rather than only challenged ones.

### The count

On borderline pitches, umpires' errors depend on the count (Figure 4). The share of borderline pitches called wrong does not separate the umpire's lean from the mix of pitches thrown in each count, so we report conditional rates: the chance that a borderline pitch outside the ABS zone is called a strike, and that one inside the zone is called a ball.

The zone expands when the pitcher is behind and shrinks once the batter has strikes. With no strikes, a borderline pitch outside the zone is called a strike 30.5% of the time at 0-0, rising to 32.7% at 1-0, 32.9% at 2-0 and 36.6% at 3-0. At 3-0, a borderline pitch inside the zone is called a ball only 15.6% of the time, the lowest of any count. After a strike, the lean reverses. At 0-1, a borderline pitch outside the zone is called a strike 18.6% of the time, and one inside the zone is called a ball 35.9% of the time, the highest of any count. With two strikes, umpires rarely call strike three on a pitch outside the zone: 14.8% at 0-2 and 10.1% at 3-2, the lowest of any count.

Over all counts, 13.6% of borderline pitches are false strikes and 12.0% are false balls. Because the count enters the call models, the challenge probabilities above take this lean into account. A called strike on a borderline pitch at 3-0 is more likely to be a miss than the same call at 0-2.

## Predicting the umpire's call

Table 1 compares the called-strike models on the test games. All four GAMs predict the call far better than a constant rate, with AUCs near 0.986. Fitting separate models for left- and right-handed batters improves on one shared location surface (log-loss change −0.00087, 95% CI −0.00115 to −0.00057), so the analyses below use separate models for each batter side.

**Table 1. Called-strike models on the test games**

| Model | Log-loss | Brier | AUC | Calibration error | Miss AUC | AIC (training) | EDF |
|---|---|---|---|---|---|---|---|
| Constant strike rate | 0.6291 | 0.2186 | 0.500 | 0.0004 | 0.567 | — | — |
| League-average, one surface | 0.1412 | 0.0433 | 0.9861 | 0.0030 | 0.9336 | 66,798 | 56 |
| League-average, surface per batter side | 0.1407 | 0.0431 | 0.9862 | 0.0030 | 0.9343 | 66,560 | 88 |
| League-average, separate models per side | 0.1403 | 0.0430 | 0.9863 | 0.0032 | 0.9347 | 66,489 | 106 |
| Umpire-specific HGAM, separate models per side | **0.1389** | **0.0426** | **0.9866** | 0.0033 | **0.9365** | **64,997** | 646 |

*Miss AUC scores the miss probability implied by each call model against observed misses. AIC and EDF are summed across the two batter-side models.*

**Umpire-specific information improves the predicted call, but only slightly.** Adding umpire terms lowers test log-loss by 0.00144 (95% CI 0.00081 to 0.00198), about 1.0% of the league-average model's log-loss. The improvement holds for both batter sides (left-handed batters: 0.1381 to 0.1368; right-handed: 0.1425 to 0.1409). It is larger on borderline pitches, where challenge decisions are made: log-loss falls from 0.4903 to 0.4858, a change of −0.00453 (95% CI −0.00672 to −0.00209), again about 0.9%. Training-set AIC falls by 1,492 despite about 540 more effective degrees of freedom. Calibration error is similar for every model (0.0030 to 0.0033).

### How umpires' zones differ

The called zone is wider than the ABS zone, mostly on the outside edge for right-handed batters (Figure 6). At reference conditions, the league-average 50% called-strike contour sits 0.8 to 1.1 inches outside the ABS border on the outside edge for right-handed batters, at all three heights we checked. Elsewhere the gap is under half an inch: 0.0 to 0.4 inches on the inside edge for both sides, and −0.3 to 0.5 inches on the outside edge for left-handed batters. The only place where the called zone is narrower than ABS is the outside edge for left-handed batters near the top of the zone.

Umpires disagree almost entirely in a band a few inches wide around the ABS border, and hardly at all well inside or well outside the zone (Figure 3). The band is strongest along the inside edge for left-handed batters and along the top of the zone. On the outside border at mid-height, the standard deviation across umpires of the predicted strike probability is 8.8 percentage points for left-handed batters and 6.9 for right-handed batters.

Umpire tendencies carry over only partly between batter sides. Across the 91 umpires, the random intercepts from the left- and right-handed models correlate at r = 0.30. Predicted strike probabilities on the outside border are essentially uncorrelated between sides (r = 0.03). An umpire with a wide outside edge against right-handed batters is not reliably wide against left-handed batters, which supports modeling each side separately.

## Perception error and teams' real challenges

Challenge success depends heavily on the perception error σ (Table 2). With σ = 0.5 in, a league-average policy at teams' real usage is right on 99.6% of its challenges. With σ = 4 in, it is right on 38.2%. Teams' real success rate, 56.9%, matches the league-average policy at σ\* = 2.53 in, which we use as the headline value.

By construction, the league-average policy at σ\* matches teams' success rate. It also matches the number of correct challenges: −0.008 per team-game relative to teams (95% CI −0.073 to 0.058). Below σ\*, the model beats teams' real challenges by a growing margin, from +0.16 correct challenges per team-game at σ = 2 to +0.74 at σ = 0.5. Above σ\*, it falls short.

The policy chooses a different mix of challenges than teams do. At σ\*, 66.0% of the league-average policy's challenges are of called strikes, against 42.2% of teams' real challenges, with success rates of 58.7% on called strikes and 52.1% on called balls. This suggests that fielding teams challenge called balls more often than their chances warrant, or that catchers judge location better than our single σ assumes. The model treats perception error as the same for both teams, so we cannot tell these apart.

Under the 2026 rule a successful challenge is kept, so using more challenges can raise the number of correct ones even as the success rate falls (Figure 5). At σ\*, the league-average policy gets the most correct challenges, 1.26 per team-game, when it uses 2.74 challenges per team-game. At teams' real usage it gets 0.97, so challenging more aggressively would yield about 29% more overturned calls.

**Where to challenge.** Figure 8 maps P(overturn) by where the team saw the pitch, at σ\* and the real-usage threshold (τ = 0.44). With a perception error of 2.5 inches, a pitch seen near the border is close to a coin flip, so the boundaries sit well away from it. At mid-height, a called ball is worth challenging only if the team saw the pitch at least 4.2 to 4.4 inches inside the ABS border. A called strike is worth challenging only if the team saw the pitch 3.7 inches outside the border, or 1.8 inches outside on the outside edge for right-handed batters. Umpire information moves these boundaries in the expected direction. For the widest-zone umpires (David Rackley for left-handed batters, Doug Eddings for right-handed batters), a called strike is more likely a miss, so its boundary moves up to 1.4 inches closer to the border. A called ball is more likely correct, so its boundary moves up to 1.5 inches deeper into the zone. For the tightest-zone umpire (Willie Traynor, for both sides), the shifts reverse, at up to 1 inch. These shifts are smaller than the perception error itself, which helps explain the small gains below.

## Does umpire-specific information improve challenges?

**Table 2. Umpire-specific vs league-average policies at matched usage**

| σ (in) | League success | Umpire success | Δ success, pp (95% CI) | Δ correct per team-game (95% CI) |
|---|---|---|---|---|
| *Teams' real usage, 1.72 per team-game* | | | | |
| 0.5 | 99.6% | 99.7% | +0.1 (0.0, 0.2) | +0.001 (−0.008, 0.010) |
| 1.0 | 91.2% | 91.2% | +0.0 (−0.4, 0.4) | +0.000 (−0.014, 0.014) |
| 1.5 | 78.8% | 78.6% | −0.2 (−0.8, 0.4) | −0.003 (−0.021, 0.016) |
| 2.0 | 66.2% | 66.6% | +0.4 (−0.4, 1.2) | +0.007 (−0.014, 0.028) |
| **2.53** | **56.5%** | **57.1%** | **+0.6 (−0.5, 1.5)** | **+0.010 (−0.015, 0.036)** |
| 3.0 | 48.8% | 49.9% | +1.1 (−0.0, 2.1) | +0.019 (−0.007, 0.042) |
| 4.0 | 38.2% | 39.0% | +0.8 (−0.3, 1.9) | +0.013 (−0.012, 0.037) |
| *2 challenges per team-game* | | | | |
| 0.5 | 99.2% | 99.1% | −0.0 (−0.1, 0.0) | −0.001 (−0.008, 0.006) |
| 1.0 | 89.1% | 89.1% | −0.0 (−0.4, 0.4) | −0.000 (−0.015, 0.014) |
| 1.5 | 75.7% | 75.5% | −0.3 (−0.9, 0.3) | −0.005 (−0.024, 0.014) |
| 2.0 | 63.3% | 63.9% | +0.6 (−0.1, 1.3) | +0.012 (−0.008, 0.032) |
| **2.53** | **53.6%** | **54.2%** | **+0.5 (−0.3, 1.3)** | **+0.010 (−0.013, 0.033)** |
| 3.0 | 46.6% | 46.9% | +0.3 (−0.7, 1.2) | +0.006 (−0.020, 0.032) |
| 4.0 | 36.3% | 36.4% | +0.1 (−0.9, 1.2) | +0.003 (−0.025, 0.029) |

*Differences are umpire-specific minus league-average. Bold rows are the headline σ\*.*

**Across the season, umpire-specific information does not measurably improve challenge decisions.** At σ\* and teams' real usage, the umpire-specific policy is right on 57.1% of its challenges against 56.5% for the league-average policy, a gain of 0.6 percentage points (95% CI −0.5 to 1.5). That is 0.010 more correct challenges per team-game (−0.015 to 0.036), or about 1.6 more overturned calls per team over a 162-game season (−2.4 to 5.8). No σ or usage level gives an interval that excludes zero (Figure 7). The point estimates are positive for σ of 2 inches or more, where calls near the border are most uncertain, and near zero below that, where the seen location alone almost settles the question.

The gain is small because the two information sets rarely disagree enough to change a decision. At σ\*, the umpire-specific and league-average challenge probabilities differ by 0.007 on average. On the pitches where a decision is in doubt (league-average P(overturn) between 0.2 and 0.8, about 8.1 per team-game), they differ by 0.031 on average, and by more than 0.05 on only 19% of those pitches. With at most a couple of challenges per team-game, few decisions flip.

## Extreme-zone umpires

Umpires' zone extremity, the mean absolute gap between the umpire's and the league's strike probability within 2 inches of the border, ranges from 2.3 to 8.1 percentage points (median 4.8). The 20% of umpires with the most extreme zones (18 umpires, 171 test games) have an extremity of at least 6.5 points. The least extreme 20% (19 umpires, 158 games) are at 3.8 points or less. Zone size, the signed version of the same gap, ranges from −7.7 points (Willie Traynor, the tightest) to +6.7 (Doug Eddings, the widest).

**Table 3. Gain from umpire-specific information by umpire extremity, σ\* = 2.53 in**

| Umpire group | Games | Δ correct per team-game (95% CI) | Challenges used, league → umpire | Δ success, pp (95% CI) |
|---|---|---|---|---|
| Least extreme 20% | 158 | +0.006 (−0.035, 0.044) | 1.72 → 1.68 | +1.4 (−0.4, 3.1) |
| Middle 60% | 488 | −0.013 (−0.046, 0.016) | 1.70 → 1.67 | +0.2 (−1.0, 1.4) |
| Most extreme 20% | 171 | **+0.073 (0.006, 0.143)** | 1.80 → 1.91 | +0.5 (−2.1, 3.2) |

**The gain is concentrated in games called by extreme-zone umpires.** At σ\*, the umpire-specific policy gets 0.073 more correct challenges per team-game in those games (95% CI 0.006 to 0.143), against essentially none in the other groups (Table 3). The gain comes mainly from making more challenges rather than more accurate ones. With the threshold fixed for the whole season, the umpire-specific policy shifts challenges into extreme-zone games (1.91 per team-game against 1.80), and keeps about the same success rate on them. The extreme-group gain excludes zero at σ = 1.5, 2 and 2.53 in, but not at the other values on the grid.

The trend across all umpires points the same way, though it is imprecise. Each percentage point of extremity adds 0.017 correct challenges per team-game at σ\* (95% CI −0.001 to 0.035), so moving from the 20th to the 80th percentile of extremity is worth about 0.045 correct challenges per team-game. The slope is significant at σ = 1.5 in (0.017, 95% CI 0.004 to 0.033) and σ = 2 in (0.020, 95% CI 0.006 to 0.034), positive but not significant at the other values, and smallest at σ = 0.5 in, where perception is good enough that the umpire hardly matters (Figure 9).

**The policy shifts challenges in the expected direction.** In games called by the widest-zone 20% of umpires, the umpire-specific policy challenges more called strikes (1.31 per team-game, against 1.18) and fewer called balls (0.48 against 0.62), since those umpires call more strikes on pitches outside the zone. In games called by the tightest-zone 20%, it does the opposite: fewer called strikes (0.91 against 1.05) and more called balls (0.74 against 0.56). Sorted by zone size rather than extremity, however, no group's gain excludes zero at σ\*.

These subgroup results come from 18 to 19 umpires per group, each with 6 to 12 test games, and from many σ and group combinations with no correction for multiple comparisons. We treat them as suggestive. Taken together, umpire information is worth little on average but may be worth something in the minority of games called by umpires with unusual zones, which is also where a team could most easily act on it.
