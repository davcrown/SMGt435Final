# 07_extreme_umpires.R
# Does umpire-specific information help more in games called by umpires whose
# zones differ most from the league's?
#
# 1. Zone extremity, from the TRAINING-game models only: for each umpire, the
#    gap between their called-strike probability and the league's within 2 in of
#    the ABS border, at reference conditions and the average zone, averaged over
#    batter sides. Signed version = zone size (+ wider than league); absolute
#    version = extremity.
# 2. In the test games, replay the league-average and umpire-specific threshold
#    policies (the thresholds that match teams' real usage overall, from 05) and
#    attribute every team-game to its home-plate umpire.
# 3. Compare the policies within extremity groups and test whether the gain
#    rises with extremity (game bootstrap).

source("R/common.R")
suppressPackageStartupMessages(library(ggplot2))

pitches <- readRDS(data_path("pitches_scored_2026.rds"))
chal    <- readRDS(data_path("challenge_eval_2026.rds"))
test    <- readRDS(data_path("challenge_scored_2026.rds"))   # held-out pitches, in game order
B <- 1000
umps <- levels(pitches$hp_umpire)

# --- 1. Zone extremity from the training-game models ------------------------------------
zb0 <- mean(pitches$strike_zone_bottom); zt0 <- mean(pitches$strike_zone_top)
ring <- expand_grid(plate_x = seq(-1.3, 1.3, by = 0.01), norm_z = seq(-0.4, 1.4, by = 0.01)) |>
  mutate(plate_z = zb0 + norm_z * (zt0 - zb0),
         dx = abs(plate_x) - ABS_EDGE_X,
         dz = pmax(plate_z - (zt0 + BALL_RADIUS), (zb0 - BALL_RADIUS) - plate_z),
         dist = if_else(dx <= 0 & dz <= 0, pmax(dx, dz), sqrt(pmax(dx, 0)^2 + pmax(dz, 0)^2))) |>
  filter(abs(dist) <= 2 / 12) |>
  select(plate_x, norm_z) |>
  at_reference(pitches)
league <- lapply(load_split("cs_league"), `[[`, "model")
ump    <- lapply(load_split("cs_ump"),    `[[`, "model")
zone <- lapply(c("L", "R"), \(side) {
  p_lg <- predict_p(league[[side]], ring)
  bind_rows(lapply(umps, \(u) {
    d <- predict_p(ump[[side]], mutate(ring, hp_umpire = factor(u, levels = umps))) - p_lg
    tibble(hp_umpire = u, stand = side, zone_size = mean(d), extremity = mean(abs(d)))
  }))
}) |> bind_rows() |>
  group_by(hp_umpire) |> summarise(zone_size = mean(zone_size), extremity = mean(extremity), .groups = "drop")

# Empirical check, training games only: called-strike rate minus ABS strike rate
# on borderline pitches
emp <- pitches |> filter(!is_test, abs(dist_edge) <= 2 / 12) |>
  group_by(hp_umpire = as.character(hp_umpire)) |>
  summarise(train_games = n_distinct(game_id), emp_zone_bias = mean(called_strike) - mean(in_zone), .groups = "drop")
zone <- zone |> left_join(emp, by = "hp_umpire")
cat(sprintf("Model zone size vs empirical training bias: r = %.2f\n", cor(zone$zone_size, zone$emp_zone_bias)))

# --- 2. Replay the policies in the test games ----------------------------------------------
tg_id   <- test$tg
pos     <- ave(seq_along(tg_id), tg_id, FUN = seq_along)
n_tg    <- max(tg_id); L <- max(pos)
to_seq  <- function(v, fill) { M <- matrix(fill, n_tg, L); M[cbind(tg_id, pos)] <- v; M }
MISS    <- to_seq(test$ump_missed, 0)
STRIKE  <- to_seq(as.integer(test$orig_called_str), 0)
tg_info <- test |> distinct(tg, game_id, hp_umpire = as.character(hp_umpire)) |> arrange(tg)
stopifnot(nrow(tg_info) == n_tg)

run_policy <- function(p, tau) {
  P <- to_seq(p, -Inf); ch <- rep(2L, n_tg); used <- hits <- used_str <- hits_str <- numeric(n_tg)
  for (j in seq_len(L)) {
    go <- P[, j] >= tau & ch > 0; hit <- go & MISS[, j] == 1
    used <- used + go; hits <- hits + hit
    used_str <- used_str + go * STRIKE[, j]; hits_str <- hits_str + hit * STRIKE[, j]
    ch <- ch - (go & !hit)
  }
  tibble(tg = seq_len(n_tg), used, hits, used_str, hits_str)
}

sigmas <- sort(unique(c(chal$sigmas, chal$sigma_head)))
col_of <- function(info, s) if (s == chal$sigma_head) paste0("p_chal_", info) else paste0("p_", info, "_s", format(s))
tg_results <- lapply(sigmas, \(s) {
  tau <- chal$matched |> filter(sigma == s, usage_target == chal$usage_actual)
  lapply(c("league", "ump"), \(info) run_policy(test[[col_of(info, s)]], tau$tau[tau$info == info]) |>
           mutate(info = info)) |>
    bind_rows() |> mutate(sigma = s)
}) |> bind_rows() |>
  left_join(tg_info, by = "tg") |>
  left_join(zone, by = "hp_umpire")

# Check: the replay reproduces 05's matched-usage results
chk <- tg_results |> group_by(sigma, info) |> summarise(success = sum(hits) / sum(used), .groups = "drop") |>
  inner_join(chal$matched |> filter(usage_target == chal$usage_actual) |> select(sigma, info, success05 = success),
             by = c("sigma", "info"))
stopifnot(max(abs(chk$success - chk$success05)) < 0.01)

# --- 3. Gain by extremity ----------------------------------------------------------------------
# Per game: umpire-specific minus league-average, summed over the game's two team-games
per_game <- tg_results |>
  group_by(sigma, game_id, hp_umpire, extremity, zone_size, info) |>
  summarise(n_tg = n(), used = sum(used), hits = sum(hits), used_str = sum(used_str), hits_str = sum(hits_str),
            .groups = "drop") |>
  pivot_wider(names_from = info, values_from = c(used, hits, used_str, hits_str))

ext_q <- quantile(zone$extremity, c(0.2, 0.8))
siz_q <- quantile(zone$zone_size, c(0.2, 0.8))
per_game <- per_game |> mutate(
  extremity_group = case_when(extremity >= ext_q[2] ~ "Most extreme 20%",
                              extremity <= ext_q[1] ~ "Least extreme 20%", TRUE ~ "Middle 60%"),
  size_group = case_when(zone_size >= siz_q[2] ~ "Widest 20%", zone_size <= siz_q[1] ~ "Tightest 20%",
                         TRUE ~ "Middle 60%"))

# Gain within a set of games, with a game-bootstrap interval
group_gain <- function(d, seed = 2026) {
  stat <- function(g) c(d_correct = sum(g$hits_ump - g$hits_league) / sum(g$n_tg),
                        d_used    = sum(g$used_ump - g$used_league) / sum(g$n_tg),
                        d_success = sum(g$hits_ump) / sum(g$used_ump) - sum(g$hits_league) / sum(g$used_league))
  set.seed(seed)
  bs <- replicate(B, stat(d[sample(nrow(d), replace = TRUE), ]))
  est <- stat(d)
  tibble(games = nrow(d), umpires = n_distinct(d$hp_umpire),
         success_league = sum(d$hits_league) / sum(d$used_league), success_ump = sum(d$hits_ump) / sum(d$used_ump),
         used_league = sum(d$used_league) / sum(d$n_tg), used_ump = sum(d$used_ump) / sum(d$n_tg),
         d_correct = est[["d_correct"]], d_correct_lo = quantile(bs["d_correct", ], 0.025), d_correct_hi = quantile(bs["d_correct", ], 0.975),
         d_used = est[["d_used"]],
         d_success = est[["d_success"]], d_success_lo = quantile(bs["d_success", ], 0.025), d_success_hi = quantile(bs["d_success", ], 0.975))
}
by_extremity <- per_game |> group_by(sigma, extremity_group) |> group_modify(\(d, k) group_gain(d)) |> ungroup()
by_size      <- per_game |> group_by(sigma, size_group)      |> group_modify(\(d, k) group_gain(d)) |> ungroup()

# Does the gain rise with extremity? Game-level slope of the gain in correct
# challenges per team-game on extremity (in percentage points), game bootstrap
slope <- per_game |> group_by(sigma) |> group_modify(\(d, k) {
  d <- d |> mutate(gain = (hits_ump - hits_league) / n_tg, x = 100 * extremity)
  fit <- function(g) coef(lm(gain ~ x, data = g))[["x"]]
  set.seed(2026)
  bs <- replicate(B, fit(d[sample(nrow(d), replace = TRUE), ]))
  tibble(slope = fit(d), slope_lo = quantile(bs, 0.025), slope_hi = quantile(bs, 0.975))
}) |> ungroup()

# Direction: in wide-zone games the umpire policy should gain on called strikes,
# in tight-zone games on called balls
by_call <- per_game |> filter(sigma == chal$sigma_head) |> group_by(size_group) |>
  # (rates are named apart from the count columns, which summarise would otherwise overwrite)
  summarise(games = n(),
            strike_success_league = sum(hits_str_league) / sum(used_str_league),
            strike_success_ump    = sum(hits_str_ump) / sum(used_str_ump),
            strike_chal_league    = sum(used_str_league) / sum(n_tg),
            strike_chal_ump       = sum(used_str_ump) / sum(n_tg),
            ball_success_league   = sum(hits_league - hits_str_league) / sum(used_league - used_str_league),
            ball_success_ump      = sum(hits_ump - hits_str_ump) / sum(used_ump - used_str_ump),
            ball_chal_league      = sum(used_league - used_str_league) / sum(n_tg),
            ball_chal_ump         = sum(used_ump - used_str_ump) / sum(n_tg), .groups = "drop")

per_umpire <- per_game |> filter(sigma == chal$sigma_head) |>
  group_by(hp_umpire, extremity, zone_size) |>
  summarise(games = n(), gain = sum(hits_ump - hits_league) / sum(n_tg), .groups = "drop") |>
  arrange(desc(extremity))

cat(sprintf("\nExtremity cut points (mean |P_ump - P_league| near the border): 20%% = %.3f, 80%% = %.3f\n", ext_q[1], ext_q[2]))
cat("\n== Gain from umpire information by extremity group (matched overall usage) ==\n")
print(by_extremity |> mutate(across(where(is.numeric), \(x) round(x, 4))), width = Inf, n = Inf)
cat("\n== By zone size ==\n")
print(by_size |> filter(sigma == chal$sigma_head) |> mutate(across(where(is.numeric), \(x) round(x, 4))), width = Inf)
cat("\n== Slope of gain (correct challenges per team-game) per 1-point increase in extremity ==\n")
print(slope |> mutate(across(where(is.numeric), \(x) signif(x, 3))))
cat("\n== Success by call type and zone-size group, headline sigma ==\n")
print(by_call |> mutate(across(where(is.numeric), \(x) round(x, 3))), width = Inf)
cat("\n== Most extreme umpires ==\n")
print(head(per_umpire, 10) |> mutate(across(where(is.numeric), \(x) round(x, 3))))

saveRDS(list(zone = zone, by_extremity = by_extremity, by_size = by_size, slope = slope, by_call = by_call,
             per_umpire = per_umpire, ext_q = ext_q, siz_q = siz_q),
        data_path("extreme_umpires_2026.rds"))

# --- Figure 9 -----------------------------------------------------------------------------------
fig <- per_game |> filter(sigma %in% c(chal$sigma_head, max(chal$sigmas))) |>
  group_by(sigma, hp_umpire, extremity) |>
  summarise(games = n(), gain = sum(hits_ump - hits_league) / sum(n_tg), .groups = "drop") |>
  left_join(slope, by = "sigma") |>
  mutate(panel = sprintf("Perception error %.2f in: slope %+.3f per point (95%% CI %+.3f, %+.3f)",
                         sigma, slope, slope_lo, slope_hi))
p9 <- ggplot(fig, aes(100 * extremity, gain)) +
  geom_hline(yintercept = 0, color = "#898781", linewidth = 0.5) +
  geom_vline(xintercept = 100 * ext_q[2], linetype = "dashed", color = "#898781", linewidth = 0.5) +
  geom_point(aes(size = games), color = "#1c5cab", alpha = 0.7) +
  geom_smooth(aes(weight = games), method = "lm", formula = y ~ x, color = "#eb6834", fill = "#fde0c5") +
  facet_wrap(~ panel, ncol = 1) +
  scale_size_continuous(range = c(1, 4), name = "Test games") +
  labs(title = "Does Umpire Information Help More With Extreme-Zone Umpires?",
       subtitle = "Per umpire: extra correct challenges per team-game from umpire-specific information, test games.\nExtremity from training games only. Dashed line: most extreme 20% of umpires.",
       x = "Zone extremity: mean |P(strike) umpire - league| within 2 in of the ABS border (percentage points)",
       y = "Gain in correct challenges per team-game") +
  theme_minimal(base_size = 11) + theme(plot.title = element_text(face = "bold"), plot.title.position = "plot")
ggsave(file.path("output", "09_extreme_umpires.png"), p9, width = 9.5, height = 8, dpi = 300, bg = "white")
