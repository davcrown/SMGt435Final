# 05_challenge_ev.R
# Builds 2026 empirical RE288 matrix, computes count-flip run swings (Delta RE),
# solves the backward-induction DP for ABS challenge value (per team), and
# evaluates each challenge policy on REALIZED overturns in held-out games.

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(tibble)
})

DATA_DIR <- "data"

data_2026 <- readRDS(file.path(DATA_DIR, "statsapi_2026.rds"))
taken     <- readRDS(file.path(DATA_DIR, "pitches_scored_2026.rds"))

base_state_of <- function(r1, r2, r3) {
  paste0(as.integer(!is.na(r1)), as.integer(!is.na(r2)), as.integer(!is.na(r3)))
}

# --- 1. Build Empirical RE288 Matrix (using all 2026 pitches) -----------------
# Runs scored from this pitch to the end of the half-inning, computed from the
# play table (pitches + non-pitch actions like steals/pickoffs, in order).
plays <- data_2026$play |>
  left_join(data_2026$event |> select(game_id, event_index, inning, half_inning),
            by = c("game_id", "event_index")) |>
  arrange(game_id, event_index, play_index) |>
  group_by(game_id, inning, half_inning) |>
  mutate(runs_roi = rev(cumsum(rev(runs_on_play)))) |>   # runs on this play and later
  ungroup()

all_pitches <- data_2026$pitch |>
  select(play_id, outs, balls, strikes) |>
  inner_join(plays |> select(play_id, game_id, inning, half_inning, runs_roi,
                             pre_runner_1b_id, pre_runner_2b_id, pre_runner_3b_id),
             by = "play_id") |>
  mutate(base_state = base_state_of(pre_runner_1b_id, pre_runner_2b_id, pre_runner_3b_id))

re288 <- all_pitches |>
  # Innings 1-8 only: 9th/extra half-innings are truncated by walk-offs or
  # start with an automatic runner, which biases run expectancy.
  filter(inning <= 8, balls %in% 0:3, strikes %in% 0:2, outs %in% 0:2) |>
  group_by(base_state, outs, balls, strikes) |>
  summarise(re = mean(runs_roi), n = n(), .groups = "drop")

stopifnot(nrow(re288) == 288)

re_lookup <- re288 |>
  mutate(key = paste(base_state, outs, balls, strikes, sep = "_")) |>
  select(key, re) |>
  deframe()

get_re <- function(base_state, outs, balls, strikes) {
  if (outs >= 3L) return(0)
  val <- re_lookup[paste(base_state, outs, balls, strikes, sep = "_")]
  if (is.na(val)) stop("Missing RE state: ", base_state, " ", outs, " outs ", balls, "-", strikes)
  unname(val)
}

walk_transition <- function(base_state) {
  b1 <- substr(base_state, 1, 1) == "1"
  b2 <- substr(base_state, 2, 2) == "1"
  b3 <- substr(base_state, 3, 3) == "1"
  list(
    base_state = paste0("1", as.integer(b1 | b2), as.integer((b1 & b2) | b3)),
    run_scored = as.integer(b1 & b2 & b3)
  )
}

# --- 2. Count-Flip Run Swing (Delta RE) for All 288 States --------------------
state_grid <- expand_grid(
  base_state = c("000", "100", "010", "001", "110", "101", "011", "111"),
  outs       = 0:2,
  balls      = 0:3,
  strikes    = 0:2
) |>
  rowwise() |>
  mutate(
    re_if_ball = if (balls == 3L) {
      wt <- walk_transition(base_state)
      wt$run_scored + get_re(wt$base_state, outs, 0L, 0L)
    } else {
      get_re(base_state, outs, balls + 1L, strikes)
    },
    re_if_strike = if (strikes == 2L) {
      get_re(base_state, outs + 1L, 0L, 0L)
    } else {
      get_re(base_state, outs, balls, strikes + 1L)
    },
    delta_re = re_if_ball - re_if_strike
  ) |>
  ungroup()

if (any(state_grid$delta_re < 0)) {
  warning(sum(state_grid$delta_re < 0), " states have negative Delta RE (sparse cells); clipped to 0.")
  state_grid$delta_re <- pmax(state_grid$delta_re, 0)
}

taken <- taken |>
  mutate(base_state = base_state_of(pre_runner_1b_id, pre_runner_2b_id, pre_runner_3b_id)) |>
  left_join(
    state_grid |> select(base_state, outs, balls, strikes, delta_re),
    by = c("base_state", "outs", "balls", "strikes")
  )
stopifnot(!anyNA(taken$delta_re))

# --- 3. Backward Induction (DP) for Challenge Option Value V(t, c) ------------
# Each team has its own 2 challenges, and can only challenge calls against it:
# batting team -> called strikes, fielding team -> called balls. Every taken
# pitch is therefore challengeable by exactly one team, so one team faces
# about half of a game's taken pitches.
taken_per_game <- data_2026$pitch |>
  filter(description %in% c("Called Strike", "Ball")) |>
  inner_join(data_2026$event |> select(game_id, event_index, inning),
             by = c("game_id", "event_index")) |>
  filter(inning <= 9) |>
  count(game_id) |>
  pull(n) |>
  mean()
T_team <- round(taken_per_game / 2)
cat(sprintf("Taken pitches per game: %.1f -> challengeable pitches per team: %d\n",
            taken_per_game, T_team))

# Use held-out games only, so the EV comparison has no in-sample optimism
taken_eval <- taken |> filter(is_test)

solve_challenge_dp <- function(p_ov, d_re, T_horizon) {
  # V[t + 1, c + 1] = expected runs from challenges with t pitches left and c challenges
  V <- matrix(0, nrow = T_horizon + 1, ncol = 3)
  for (t in seq_len(T_horizon)) {
    for (c in 1:2) {
      v_keep <- V[t, c + 1]          # successful challenge is retained
      v_lose <- V[t, c]              # failed challenge is lost
      ev_challenge <- p_ov * (d_re + v_keep) + (1 - p_ov) * v_lose
      V[t + 1, c + 1] <- mean(pmax(ev_challenge, v_keep))
    }
  }
  V
}

# Play out a policy on real pitches and score it with the REAL outcomes
# (ump_missed), not the model's own probabilities.
simulate_policy <- function(V, p_ov, d_re, missed, T_horizon, n_games = 20000, seed = 2026) {
  set.seed(seed)
  n_ch  <- rep(2L, n_games)
  runs  <- numeric(n_games)
  n_used <- numeric(n_games)
  for (t in T_horizon:1) {
    i  <- sample.int(length(p_ov), n_games, replace = TRUE)
    c1 <- n_ch + 1L
    v_keep <- V[cbind(t, c1)]
    v_lose <- V[cbind(t, pmax(n_ch, 1L))]
    go <- n_ch > 0 & (p_ov[i] * (d_re[i] + v_keep) + (1 - p_ov[i]) * v_lose > v_keep)
    hit <- go & missed[i] == 1
    runs   <- runs + ifelse(hit, d_re[i], 0)
    n_used <- n_used + go
    n_ch   <- n_ch - as.integer(go & !hit)
  }
  c(runs = mean(runs), challenges = mean(n_used))
}

eval_policy <- function(p_col) {
  p <- taken_eval[[p_col]]
  V <- solve_challenge_dp(p, taken_eval$delta_re, T_team)
  sim <- simulate_policy(V, p, taken_eval$delta_re, taken_eval$ump_missed, T_team)
  list(
    table = tibble(
      pitches_remaining = 0:T_team,
      V_c0 = V[, 1], V_c1 = V[, 2], V_c2 = V[, 3],
      dV_c1 = V[, 2] - V[, 1],
      dV_c2 = V[, 3] - V[, 2]
    ),
    predicted = V[T_team + 1, 3],
    realized  = sim[["runs"]],
    challenges = sim[["challenges"]]
  )
}

res_league <- eval_policy("p_overturn_league")
res_ump    <- eval_policy("p_overturn_ump")
dp_ump     <- res_ump$table

ev_summary <- tibble(
  policy                   = c("League-Average Prior", "Umpire-Specific Scouting"),
  predicted_runs_team_game = c(res_league$predicted, res_ump$predicted),
  realized_runs_team_game  = c(res_league$realized,  res_ump$realized),
  challenges_team_game     = c(res_league$challenges, res_ump$challenges),
  realized_runs_per_162    = realized_runs_team_game * 162
)

print(ev_summary)

# --- 4. Save Outputs ----------------------------------------------------------
saveRDS(re288,      file.path(DATA_DIR, "re288_2026.rds"))
saveRDS(state_grid, file.path(DATA_DIR, "count_flip_delta_re_2026.rds"))
saveRDS(dp_ump,     file.path(DATA_DIR, "dp_value_table_ump_2026.rds"))
saveRDS(ev_summary, file.path(DATA_DIR, "ev_summary_2026.rds"))
