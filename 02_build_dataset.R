library(sabRmetrics)
library(dplyr)

data_2026    <- readRDS("data/statsapi_2026.rds")
umpires_2026 <- readRDS("data/umpires_2026.rds")

n_no_ump <- sum(is.na(umpires_2026$hp_umpire))
if (n_no_ump > 0) warning(n_no_ump, " games have no HP umpire; their pitches will be dropped. Re-run 01_pull_data.R.")

# 2026 ABS zone constants (ft)
zone_half_width <- 17 / 2 / 12   # 0.7083 ft
ball_radius     <- 1.45 / 12     # 0.1208 ft
ABS_PLANE_Y     <- 17 / 24       # ABS judges the pitch at the middle of the plate (8.5 in)

# Game-state columns: inning/handedness from the event (plate appearance),
# base runners from the play (state at the moment of this pitch)
event_cols <- data_2026$event |>
  select(game_id, event_index, inning, half_inning, batter_id, pitcher_id, bat_side, pitch_hand)
play_cols <- data_2026$play |>
  select(play_id, pre_runner_1b_id, pre_runner_2b_id, pre_runner_3b_id)

# 1. Filter to taken pitches & compute TrackMan movement metrics
pitches_2026 <- data_2026$pitch |>
  filter(description %in% c("Called Strike", "Ball")) |>
  get_quadratic_coef(source = "statsapi") |>
  get_trackman_metrics() |>
  mutate(
    # Re-measure location at the ABS plane (mid-plate) instead of the front of the plate.
    # Agreement with ABS challenge rulings: 99.4% at mid-plate vs 84% at the front.
    abs_time = (-by - sqrt(by^2 - 4 * (ay / 2) * (cy - ABS_PLANE_Y))) / (2 * (ay / 2)),
    plate_x  = ax * abs_time^2 / 2 + bx * abs_time + cx,
    plate_z  = az * abs_time^2 / 2 + bz * abs_time + cz
  ) |>
  left_join(umpires_2026, by = "game_id") |>
  left_join(event_cols, by = c("game_id", "event_index")) |>
  left_join(play_cols, by = "play_id")

# 2. Build modeling dataset
model_df <- pitches_2026 |>
  mutate(
    # Movement in inches
    hvb = horz_break,
    ivb = induced_vert_break,

    # Normalized vertical zone (0 = bottom, 1 = top)
    norm_z = (plate_z - strike_zone_bottom) / (strike_zone_top - strike_zone_bottom),

    # ABS zone: any part of the ball touching the zone at mid-plate
    in_zone = abs(plate_x) <= (zone_half_width + ball_radius) &
      plate_z >= (strike_zone_bottom - ball_radius) &
      plate_z <= (strike_zone_top + ball_radius),

    # Recover umpire's INITIAL call before ABS overturn
    final_called_str = description == "Called Strike",
    abs_challenged   = coalesce(abs_challenged, FALSE),
    abs_overturned   = coalesce(abs_overturned, FALSE),
    orig_called_str  = if_else(abs_overturned, !final_called_str, final_called_str),

    # Binary target: 1 if umpire's original call missed the ABS zone
    ump_missed = as.integer(orig_called_str != in_zone),

    # Factors for HGAM
    count_str = factor(paste0(balls, "-", strikes)),
    stand     = factor(bat_side),
    p_throws  = factor(pitch_hand),
    hp_umpire = factor(hp_umpire)
  ) |>
  filter(
    balls %in% 0:3, strikes %in% 0:2,   # drop a few impossible counts (e.g. 0-3)
    !is.na(plate_x), !is.na(norm_z),
    !is.na(hvb), !is.na(ivb),
    !is.na(hp_umpire)
  ) |>
  mutate(count_str = droplevels(count_str))

# Sanity check: label should match ABS on challenged pitches
chk <- model_df |> filter(abs_challenged)
cat(sprintf("Taken pitches kept: %d | umpires: %d | label agrees with ABS on %d challenges: %.1f%%\n",
            nrow(model_df), nlevels(model_df$hp_umpire), nrow(chk),
            100 * mean(chk$in_zone == chk$final_called_str)))

saveRDS(model_df, "data/model_df_2026.rds")
