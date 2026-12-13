# 02_build_dataset.R
# Builds the modeling table: one row per taken pitch (called strike or ball)
# with location re-measured at the ABS plane, the ABS zone call, the umpire's
# original call, the miss label, game state, the team allowed to challenge each
# call, and the time-based train/test split (earlier games train, later games test).

source("R/common.R")
library(sabRmetrics)

data_2026    <- readRDS(data_path("statsapi_2026.rds"))
umpires_2026 <- readRDS(data_path("umpires_2026.rds"))
n_no_ump <- sum(is.na(umpires_2026$hp_umpire))
if (n_no_ump > 0) warning(n_no_ump, " games have no HP umpire; their pitches will be dropped. Re-run 01_pull_data.R.")

# Inning/handedness from the plate appearance; base runners at the moment of the pitch
event_cols <- data_2026$event |>
  select(game_id, event_index, inning, half_inning, batter_id, pitcher_id, bat_side, pitch_hand)
game_cols <- data_2026$game |>
  transmute(game_id, game_date = as.Date(date), team_id_away, team_id_home)
play_cols <- data_2026$play |>
  select(play_id, pre_runner_1b_id, pre_runner_2b_id, pre_runner_3b_id)

model_df <- data_2026$pitch |>
  filter(description %in% c("Called Strike", "Ball")) |>
  get_quadratic_coef(source = "statsapi") |>   # fit the pitch's flight path
  get_trackman_metrics() |>                    # horizontal / induced vertical break (in)
  mutate(
    # Location where the flight path crosses the ABS plane (mid-plate), not the
    # front of the plate. Agreement with ABS challenge rulings: 99.4% vs 84%.
    abs_time = (-by - sqrt(by^2 - 4 * (ay / 2) * (cy - ABS_PLANE_Y))) / (2 * (ay / 2)),
    plate_x  = ax * abs_time^2 / 2 + bx * abs_time + cx,
    plate_z  = az * abs_time^2 / 2 + bz * abs_time + cz
  ) |>
  left_join(umpires_2026, by = "game_id") |>
  left_join(event_cols, by = c("game_id", "event_index")) |>
  left_join(play_cols, by = "play_id") |>
  left_join(game_cols, by = "game_id") |>
  mutate(
    hvb    = horz_break,
    ivb    = induced_vert_break,
    norm_z = (plate_z - strike_zone_bottom) / (strike_zone_top - strike_zone_bottom),  # 0 = bottom, 1 = top

    # ABS zone: any part of the ball touching the zone at mid-plate
    in_zone = abs(plate_x) <= ABS_EDGE_X &
      plate_z >= strike_zone_bottom - BALL_RADIUS &
      plate_z <= strike_zone_top + BALL_RADIUS,

    # Signed distance to the ABS border (ft): negative = inside the zone
    dx_edge   = abs(plate_x) - ABS_EDGE_X,
    dz_edge   = pmax(plate_z - (strike_zone_top + BALL_RADIUS), (strike_zone_bottom - BALL_RADIUS) - plate_z),
    dist_edge = if_else(in_zone, pmax(dx_edge, dz_edge), sqrt(pmax(dx_edge, 0)^2 + pmax(dz_edge, 0)^2)),
    edge_side = factor(if_else(dx_edge > dz_edge, "side",
                               if_else(plate_z > (strike_zone_top + strike_zone_bottom) / 2, "top", "bottom"))),

    # Recover the umpire's ORIGINAL call: undo ABS overturns
    final_called_str = description == "Called Strike",
    abs_challenged   = coalesce(abs_challenged, FALSE),
    abs_overturned   = coalesce(abs_overturned, FALSE),
    orig_called_str  = if_else(abs_overturned, !final_called_str, final_called_str),

    # Only the team a call goes against may challenge it: the batting team
    # challenges called strikes, the fielding team called balls
    bat_team_id   = if_else(half_inning == "top", team_id_away, team_id_home),
    field_team_id = if_else(half_inning == "top", team_id_home, team_id_away),
    chal_team_id  = if_else(orig_called_str, bat_team_id, field_team_id),

    # Target: 1 if the umpire's original call disagreed with the ABS zone
    ump_missed = as.integer(orig_called_str != in_zone),
    # Model outcome: the umpire's original call (1 = strike)
    called_strike = as.integer(orig_called_str),

    count_str = factor(paste0(balls, "-", strikes)),
    stand     = factor(bat_side),
    p_throws  = factor(pitch_hand),
    hp_umpire = factor(hp_umpire)
  ) |>
  filter(balls %in% 0:3, strikes %in% 0:2,   # drop a few impossible counts
         !is.na(plate_x), !is.na(norm_z), !is.na(hvb), !is.na(ivb), !is.na(hp_umpire)) |>
  mutate(count_str = droplevels(count_str))

# Time-based split: models are fit on the first two thirds of the season's games
# and tested on the rest, so umpire information comes only from earlier games,
# as it would for a team scouting the umpire before a game.
game_dates  <- sort(distinct(model_df, game_id, game_date)$game_date)
TEST_START  <- game_dates[ceiling(TRAIN_SHARE * length(game_dates))]
model_df$is_test <- model_df$game_date >= TEST_START
test_game_ids <- unique(model_df$game_id[model_df$is_test])
stopifnot(!anyNA(model_df$chal_team_id), !anyNA(model_df$game_date))

chk <- model_df |> filter(abs_challenged)
cat(sprintf("Taken pitches: %d | umpires: %d | test games: %d (from %s) | label agrees with ABS on %d challenges: %.1f%%\n",
            nrow(model_df), nlevels(model_df$hp_umpire), length(test_game_ids), TEST_START, nrow(chk),
            100 * mean(chk$in_zone == chk$final_called_str)))

saveRDS(model_df, data_path("model_df_2026.rds"))
