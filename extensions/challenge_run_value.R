# extensions/challenge_run_value.R  (future-work extension; not part of run_all.R)
# Run from the project folder:  Rscript extensions/challenge_run_value.R
# Preliminary estimate of what a team's challenges are worth in runs. It uses the
# call-aware challenge probabilities from 05_challenge_decisions.R at the
# headline perception error.
# 1. Builds the 2026 empirical run-expectancy matrix over 288 states
#    (8 base states x 3 outs x 12 counts).
# 2. Computes each state's count-flip run swing: RE if the pitch is a ball minus
#    RE if it is a strike (Delta RE), i.e. the value of overturning a call.
# 3. Solves a backward-induction DP for the value of a team's two ABS challenges.
# 4. Plays each challenge policy on REAL held-out pitches and scores it with the
#    realized outcomes (did the umpire actually miss?), not the model's beliefs.

source("R/common.R")
library(tibble)

data_2026 <- readRDS(data_path("statsapi_2026.rds"))
taken     <- readRDS(data_path("challenge_scored_2026.rds"))   # held-out pitches only

base_state_of <- function(r1, r2, r3) paste0(as.integer(!is.na(r1)), as.integer(!is.na(r2)), as.integer(!is.na(r3)))

# --- 1. RE288 -------------------------------------------------------------------
# Runs scored from each play to the end of the half-inning (plays include
# non-pitch actions such as steals and pickoffs, in order).
plays <- data_2026$play |>
  left_join(data_2026$event |> select(game_id, event_index, inning, half_inning), by = c("game_id", "event_index")) |>
  arrange(game_id, event_index, play_index) |>
  group_by(game_id, inning, half_inning) |>
  mutate(runs_roi = rev(cumsum(rev(runs_on_play)))) |>
  ungroup()

re288 <- data_2026$pitch |>
  select(play_id, outs, balls, strikes) |>
  inner_join(plays |> select(play_id, inning, runs_roi, pre_runner_1b_id, pre_runner_2b_id, pre_runner_3b_id),
             by = "play_id") |>
  # Innings 1-8 only: 9th/extra innings are cut short by walk-offs or start
  # with an automatic runner, which biases run expectancy
  filter(inning <= 8, balls %in% 0:3, strikes %in% 0:2, outs %in% 0:2) |>
  mutate(base_state = base_state_of(pre_runner_1b_id, pre_runner_2b_id, pre_runner_3b_id)) |>
  group_by(base_state, outs, balls, strikes) |>
  summarise(re = mean(runs_roi), n = n(), .groups = "drop")
stopifnot(nrow(re288) == 288)

re_lookup <- deframe(re288 |> transmute(key = paste(base_state, outs, balls, strikes, sep = "_"), re))
get_re <- function(base_state, outs, balls, strikes) {
  if (outs >= 3L) return(0)
  unname(re_lookup[[paste(base_state, outs, balls, strikes, sep = "_")]])
}

# Ball four forces runners ahead; a run scores only with the bases loaded
walk_transition <- function(bs) {
  b <- strsplit(bs, "")[[1]] == "1"
  list(base_state = paste0("1", as.integer(b[1] | b[2]), as.integer((b[1] & b[2]) | b[3])),
       run_scored = as.integer(all(b)))
}

# --- 2. Count-flip run swing (Delta RE) ------------------------------------------
state_grid <- expand_grid(base_state = c("000", "100", "010", "001", "110", "101", "011", "111"),
                          outs = 0:2, balls = 0:3, strikes = 0:2) |>
  rowwise() |>
  mutate(
    re_if_ball   = if (balls == 3L) { w <- walk_transition(base_state); w$run_scored + get_re(w$base_state, outs, 0L, 0L) }
                   else get_re(base_state, outs, balls + 1L, strikes),
    re_if_strike = if (strikes == 2L) get_re(base_state, outs + 1L, 0L, 0L)
                   else get_re(base_state, outs, balls, strikes + 1L),
    delta_re     = re_if_ball - re_if_strike
  ) |>
  ungroup()
if (any(state_grid$delta_re < 0)) {
  warning(sum(state_grid$delta_re < 0), " states have negative Delta RE (sparse cells); clipped to 0.")
  state_grid$delta_re <- pmax(state_grid$delta_re, 0)
}

taken <- taken |>
  mutate(base_state = base_state_of(pre_runner_1b_id, pre_runner_2b_id, pre_runner_3b_id)) |>
  left_join(state_grid |> select(base_state, outs, balls, strikes, delta_re),
            by = c("base_state", "outs", "balls", "strikes"))
stopifnot(!anyNA(taken$delta_re))

# --- 3. Challenge DP -----------------------------------------------------------------
# Each team has 2 challenges and may only challenge calls against it (batting
# team: called strikes; fielding team: called balls), so each team faces about
# half of a game's taken pitches. A successful challenge is retained.
taken_per_game <- data_2026$pitch |>
  filter(description %in% c("Called Strike", "Ball")) |>
  inner_join(data_2026$event |> select(game_id, event_index, inning), by = c("game_id", "event_index")) |>
  filter(inning <= 9) |>
  count(game_id) |>
  pull(n) |>
  mean()
T_team <- round(taken_per_game / 2)
cat(sprintf("Taken pitches per game: %.1f -> challengeable pitches per team: %d\n", taken_per_game, T_team))

taken_eval <- taken   # held-out games only: no in-sample optimism

# V[t + 1, c + 1] = expected runs from challenges with t pitches left and c challenges.
# Pitches are drawn i.i.d. from the empirical (p_overturn, Delta RE) distribution.
solve_challenge_dp <- function(p_ov, d_re, T_horizon) {
  V <- matrix(0, nrow = T_horizon + 1, ncol = 3)
  for (t in seq_len(T_horizon)) for (c in 1:2) {
    v_keep <- V[t, c + 1]
    v_lose <- V[t, c]
    ev_challenge <- p_ov * (d_re + v_keep) + (1 - p_ov) * v_lose
    V[t + 1, c + 1] <- mean(pmax(ev_challenge, v_keep))
  }
  V
}

# Monte Carlo: play the DP's policy on resampled real pitches, scoring with the
# REAL outcome (ump_missed), not the model's probability
simulate_policy <- function(V, p_ov, d_re, missed, T_horizon, n_games = 20000, seed = 2026) {
  set.seed(seed)
  n_ch <- rep(2L, n_games); runs <- numeric(n_games); n_used <- numeric(n_games)
  for (t in T_horizon:1) {
    i      <- sample.int(length(p_ov), n_games, replace = TRUE)
    v_keep <- V[cbind(t, n_ch + 1L)]
    v_lose <- V[cbind(t, pmax(n_ch, 1L))]
    go     <- n_ch > 0 & (p_ov[i] * (d_re[i] + v_keep) + (1 - p_ov[i]) * v_lose > v_keep)
    hit    <- go & missed[i] == 1
    runs   <- runs + ifelse(hit, d_re[i], 0)
    n_used <- n_used + go
    n_ch   <- n_ch - as.integer(go & !hit)
  }
  c(runs = mean(runs), challenges = mean(n_used))
}

eval_policy <- function(p_col) {
  p   <- taken_eval[[p_col]]
  V   <- solve_challenge_dp(p, taken_eval$delta_re, T_team)
  sim <- simulate_policy(V, p, taken_eval$delta_re, taken_eval$ump_missed, T_team)
  list(table = tibble(pitches_remaining = 0:T_team, V_c0 = V[, 1], V_c1 = V[, 2], V_c2 = V[, 3],
                      dV_c1 = V[, 2] - V[, 1], dV_c2 = V[, 3] - V[, 2]),
       predicted = V[T_team + 1, 3], realized = sim[["runs"]], challenges = sim[["challenges"]])
}

res <- list(league = eval_policy("p_chal_league"), ump = eval_policy("p_chal_ump"))
ev_summary <- tibble(
  policy                   = c("League-Average Prior", "Umpire-Specific Scouting"),
  predicted_runs_team_game = sapply(res, `[[`, "predicted"),
  realized_runs_team_game  = sapply(res, `[[`, "realized"),
  challenges_team_game     = sapply(res, `[[`, "challenges"),
  realized_runs_per_162    = realized_runs_team_game * 162
)
print(ev_summary)

saveRDS(re288,          data_path("re288_2026.rds"))
saveRDS(state_grid,     data_path("count_flip_delta_re_2026.rds"))
saveRDS(res$ump$table,  data_path("ext_dp_value_table_ump_2026.rds"))
saveRDS(ev_summary,     data_path("ext_ev_summary_2026.rds"))

# --- 5. Threshold frontier figure ---------------------------------------------------------
# Challenge iff p > dV / (Delta RE + dV), where dV is the value of the challenge at stake
library(ggplot2)
dp_ump   <- res$ump$table
T_max    <- max(dp_ump$pitches_remaining)
early_dv <- dp_ump |> filter(pitches_remaining == T_max)
late_dv  <- dp_ump |> filter(pitches_remaining == round(T_max * 0.25))
states   <- c("2 challenges (1st inning)" = early_dv$dV_c2, "1 challenge (1st inning)" = early_dv$dV_c1,
              "1 challenge (7th inning)"  = late_dv$dV_c1)
frontier_df <- expand_grid(delta_re = seq(0.03, 0.70, length.out = 200), state = names(states)) |>
  mutate(p_threshold = states[state] / (delta_re + states[state]))
p5 <- ggplot(frontier_df, aes(delta_re, p_threshold, color = state)) +
  geom_line(linewidth = 1.1) +
  scale_color_manual(values = setNames(c("#1c5cab", "#eb6834", "#52514e"), names(states)), name = NULL) +
  scale_y_continuous(labels = scales::percent_format(accuracy = 1), limits = c(0, 1)) +
  labs(title = "Extension: run-value challenge threshold",
       subtitle = "Challenge when P(overturn) exceeds the curve, p* = dV / (Delta RE + dV)",
       x = "Count-flip run swing (Delta RE)", y = "Minimum overturn probability") +
  theme_minimal(base_size = 11) + theme(legend.position = "top")
ggsave(file.path("output", "ext_challenge_frontier.png"), p5, width = 9, height = 5.5, dpi = 300, bg = "white")
