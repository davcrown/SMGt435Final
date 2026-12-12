# 06_broader_trends_viz.R
# Generates 5 league-wide umpire trend & ABS decision visuals from 2026 RDS outputs.

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(ggplot2)
  library(mgcv)
  library(scales)
})

has_repel  <- requireNamespace("ggrepel", quietly = TRUE)
DATA_DIR   <- "data"
OUTPUT_DIR <- "output"
dir.create(OUTPUT_DIR, showWarnings = FALSE)

# Shared palette & theme
ink       <- "#0b0b0b"
ink_2     <- "#52514e"
muted     <- "#898781"
accent    <- "#eb6834"
blue_main <- "#1c5cab"

theme_ump <- function() {
  theme_minimal(base_size = 11) +
    theme(
      plot.background     = element_rect(fill = "white", color = NA),
      panel.grid.minor    = element_blank(),
      panel.grid.major    = element_line(color = "#ecebe8", linewidth = 0.35),
      plot.title          = element_text(face = "bold", color = ink, size = 13.5),
      plot.subtitle       = element_text(color = ink_2, size = 9.5, margin = margin(b = 10)),
      plot.caption        = element_text(color = muted, size = 8, hjust = 0),
      axis.title          = element_text(color = ink_2, size = 9.5),
      axis.text           = element_text(color = muted, size = 8.5),
      legend.title        = element_text(color = ink, size = 9, face = "bold"),
      legend.text         = element_text(color = ink_2, size = 8.5),
      plot.title.position = "plot"
    )
}

# --- Load 2026 Outputs --------------------------------------------------------
pitches <- readRDS(file.path(DATA_DIR, "pitches_scored_2026.rds"))
# Umpire-specific HGAMs fit separately for left- and right-handed batters (03d)
ump_models <- list(L = readRDS(file.path("models", "gam_ump_LHB_2026.rds"))$model,
                   R = readRDS(file.path("models", "gam_ump_RHB_2026.rds"))$model)
dp_ump  <- readRDS(file.path(DATA_DIR, "dp_value_table_ump_2026.rds"))

if (!"game_id" %in% names(pitches) && "game_pk" %in% names(pitches)) {
  pitches$game_id <- pitches$game_pk
}

MIN_GAMES <- 15

ump_stats <- pitches |>
  mutate(
    is_borderline  = abs(signed_dist_edge) <= (2 / 12),
    abs_challenged = coalesce(as.logical(abs_challenged), FALSE),
    abs_overturned = coalesce(as.logical(abs_overturned), FALSE)
  ) |>
  group_by(hp_umpire) |>
  summarise(
    games          = n_distinct(game_id),
    taken_pitches  = n(),
    miss_rate_all  = mean(ump_missed, na.rm = TRUE),
    miss_rate_edge = mean(ump_missed[is_borderline], na.rm = TRUE),
    zone_bias      = mean(as.integer(orig_called_str) - as.integer(in_zone), na.rm = TRUE),
    challenges     = sum(abs_challenged, na.rm = TRUE),
    overturn_rate  = ifelse(challenges > 0,
                            mean(abs_overturned[abs_challenged], na.rm = TRUE),
                            NA_real_),
    .groups = "drop"
  ) |>
  filter(games >= MIN_GAMES)

label_umps <- ump_stats |>
  filter(
    miss_rate_edge >= quantile(miss_rate_edge, 0.95, na.rm = TRUE) |
      miss_rate_edge <= quantile(miss_rate_edge, 0.05, na.rm = TRUE) |
      abs(zone_bias) >= quantile(abs(zone_bias), 0.95, na.rm = TRUE)
  )

# ==============================================================================
# PLOT 1: Umpire Zone Archetypes (Tight vs. Wide & Borderline Miss Rate)
# ==============================================================================
p1 <- ggplot(ump_stats, aes(x = zone_bias, y = miss_rate_edge)) +
  geom_vline(xintercept = 0, linetype = "dashed", color = muted, linewidth = 0.6) +
  geom_hline(yintercept = mean(ump_stats$miss_rate_edge, na.rm = TRUE),
             linetype = "dotted", color = muted, linewidth = 0.6) +
  geom_point(aes(size = games, color = abs(zone_bias)), alpha = 0.85) +
  scale_color_gradient(low = blue_main, high = accent, guide = "none") +
  scale_size_continuous(range = c(2.2, 6), name = "Games Called") +
  scale_x_continuous(labels = percent_format(accuracy = 0.1, style_positive = "plus")) +
  scale_y_continuous(labels = percent_format(accuracy = 1)) +
  labs(
    title    = "2026 MLB Umpire Tendencies: Zone Size Bias vs. Edge Miss Rate",
    subtitle = sprintf("Umpires with %d+ games | Edge = pitches within 2 inches of the ABS border", MIN_GAMES),
    x        = "Directional Zone Bias (Called Strike % minus True ABS Strike %)\n← Tighter Zone | Wider Zone →",
    y        = "Miss Rate on Borderline Pitches",
    caption  = "Source: 2026 MLB Stats API via sabRmetrics"
  ) +
  theme_ump()

if (has_repel) {
  p1 <- p1 + ggrepel::geom_text_repel(
    data = label_umps, aes(label = hp_umpire),
    size = 3, color = ink, box.padding = 0.35, max.overlaps = 15
  )
}

ggsave(file.path(OUTPUT_DIR, "01_umpire_archetypes.png"), p1,
       width = 9.5, height = 6, dpi = 300, bg = "white")

# ==============================================================================
# PLOT 2: Selection Bias Check — True Miss Rate vs. Challenge Overturn Rate
# ==============================================================================
r_val <- cor(ump_stats$miss_rate_all, ump_stats$overturn_rate, use = "complete.obs")
r_word <- if (abs(r_val) < 0.3) "Weak" else if (abs(r_val) < 0.6) "Moderate" else "Strong"

p2 <- ggplot(ump_stats, aes(x = miss_rate_all, y = overturn_rate)) +
  geom_smooth(method = "lm", se = TRUE, color = blue_main, fill = "#cde2fb", linewidth = 0.8) +
  geom_point(aes(size = challenges), color = ink, alpha = 0.75) +
  scale_x_continuous(labels = percent_format(accuracy = 0.5)) +
  scale_y_continuous(labels = percent_format(accuracy = 1)) +
  scale_size_continuous(range = c(2, 6), name = "Challenges Faced") +
  labs(
    title    = "Why Challenged-Only Overturn Rates Distort Umpire Accuracy",
    subtitle = sprintf("%s alignment between true miss rate and overturn rate (r = %.2f); challenges are a selected sample", r_word, r_val),
    x        = "True Miss Rate (All Taken Pitches)",
    y        = "ABS Overturn Rate (Challenged Pitches Only)"
  ) +
  theme_ump()

if (has_repel) {
  p2 <- p2 + ggrepel::geom_text_repel(
    data = label_umps, aes(label = hp_umpire),
    size = 3, color = ink_2, box.padding = 0.3, max.overlaps = 12
  )
}

ggsave(file.path(OUTPUT_DIR, "02_selection_bias_check.png"), p2,
       width = 9, height = 5.8, dpi = 300, bg = "white")

# ==============================================================================
# PLOT 3: Spatial Variance Map — Where Umpires Diverge Most Across the Zone
# ==============================================================================
zone_half_width <- 17 / 2 / 12
ball_radius     <- 1.45 / 12
mean_zone_ht    <- mean(pitches$strike_zone_top - pitches$strike_zone_bottom, na.rm = TRUE)
stopifnot(is.finite(mean_zone_ht))
ball_r_norm     <- ball_radius / mean_zone_ht

qual_umps <- as.character(ump_stats$hp_umpire)

var_grid <- expand_grid(
  stand     = c("L", "R"),
  plate_x   = seq(-1.4, 1.4, length.out = 70),
  norm_z    = seq(-0.35, 1.35, length.out = 70),
  hp_umpire = factor(qual_umps, levels = levels(pitches$hp_umpire))
) |>
  mutate(
    hvb       = mean(pitches$hvb, na.rm = TRUE),
    ivb       = mean(pitches$ivb, na.rm = TRUE),
    p_throws  = factor("R",   levels = levels(pitches$p_throws)),
    count_str = factor("0-0", levels = levels(pitches$count_str))
  )

var_grid$p_ump <- NA_real_
for (side in c("L", "R")) {
  i <- var_grid$stand == side
  var_grid$p_ump[i] <- as.numeric(predict(ump_models[[side]], newdata = var_grid[i, ], type = "response"))
}

spatial_var <- var_grid |>
  mutate(panel = if_else(stand == "L",
                         "Left-handed batters (inside = right)",
                         "Right-handed batters (inside = left)")) |>
  group_by(panel, plate_x, norm_z) |>
  summarise(
    mean_miss = mean(p_ump, na.rm = TRUE),
    sd_miss   = sd(p_ump, na.rm = TRUE),
    .groups   = "drop"
  )

p3 <- ggplot(spatial_var, aes(x = plate_x, y = norm_z, fill = sd_miss)) +
  geom_raster(interpolate = TRUE) +
  annotate("rect",
           xmin = -zone_half_width - ball_radius, xmax = zone_half_width + ball_radius,
           ymin = -ball_r_norm, ymax = 1 + ball_r_norm,
           fill = NA, color = ink_2, linewidth = 0.4, linetype = "22") +
  annotate("rect", xmin = -zone_half_width, xmax = zone_half_width,
           ymin = 0, ymax = 1, fill = NA, color = ink, linewidth = 0.85) +
  scale_fill_gradientn(
    colours = c("#fcfcfb", "#fde0c5", "#f6a97a", "#eb6834", "#9e2a1c"),
    labels  = percent_format(accuracy = 0.5),
    name    = "Between-Umpire\nSD of Miss Prob."
  ) +
  coord_fixed(ratio = mean_zone_ht, xlim = c(-1.4, 1.4), ylim = c(-0.35, 1.35), expand = FALSE) +
  scale_y_continuous(breaks = c(0, 0.5, 1), labels = c("Bottom", "Middle", "Top")) +
  scale_x_continuous(breaks = c(-1, -0.708, 0, 0.708, 1),
                     labels = c("-1.0", "Edge", "0", "Edge", "1.0")) +
  facet_wrap(~ panel) +
  labs(
    title    = "Where Umpire Scouting Matters Most",
    subtitle = "Between-umpire SD in predicted miss probability, from umpire-specific HGAMs fit per batter side\n(RHP, 0-0, avg. movement). Catcher's view.",
    x        = "Horizontal location (ft from center of plate)",
    y        = "Height within batter's ABS zone"
  ) +
  theme_ump() +
  theme(panel.grid = element_blank(), panel.spacing = unit(1.5, "lines"))

ggsave(file.path(OUTPUT_DIR, "03_spatial_umpire_variance.png"), p3,
       width = 12, height = 6.2, dpi = 300, bg = "white")

# ==============================================================================
# PLOT 4: Count-Based Umpire Bias (False Strikes vs. False Balls by Count)
# ==============================================================================
count_trends <- pitches |>
  filter(balls %in% 0:3, strikes %in% 0:2, abs(signed_dist_edge) <= (2 / 12)) |>
  mutate(
    count_str    = factor(paste0(balls, "-", strikes),
                          levels = c("0-0","1-0","2-0","3-0",
                                     "0-1","1-1","2-1","3-1",
                                     "0-2","1-2","2-2","3-2")),
    false_strike = as.integer(orig_called_str & !in_zone),
    false_ball   = as.integer(!orig_called_str & in_zone)
  ) |>
  group_by(count_str) |>
  summarise(
    `False Strike (Expanded Zone)` = mean(false_strike, na.rm = TRUE),
    `False Ball (Shrunk Zone)`     = mean(false_ball,   na.rm = TRUE),
    .groups = "drop"
  ) |>
  pivot_longer(-count_str, names_to = "error_type", values_to = "rate")

p4 <- ggplot(count_trends, aes(x = count_str, y = rate, fill = error_type)) +
  geom_col(position = "dodge", width = 0.72) +
  scale_fill_manual(
    values = c("False Strike (Expanded Zone)" = accent,
               "False Ball (Shrunk Zone)"     = blue_main),
    name = "Error Type"
  ) +
  scale_y_continuous(labels = percent_format(accuracy = 1)) +
  labs(
    title    = "League-Wide Count Bias on Borderline Pitches (Within 2\" of ABS Edge)",
    subtitle = "Share of borderline taken pitches called wrong, by error direction and count",
    x        = "Ball-Strike Count",
    y        = "Error Rate on Borderline Pitches"
  ) +
  theme_ump() +
  theme(legend.position = "top")

ggsave(file.path(OUTPUT_DIR, "04_count_bias_trends.png"), p4,
       width = 9.5, height = 5.4, dpi = 300, bg = "white")

# ==============================================================================
# PLOT 5: Optimal ABS Challenge Frontier (Start of Game vs. Late Game)
# ==============================================================================
T_max    <- max(dp_ump$pitches_remaining)
early_dv <- dp_ump |> filter(pitches_remaining == T_max)
late_dv  <- dp_ump |> filter(pitches_remaining == round(T_max * 0.25))

frontier_df <- expand_grid(
  delta_re = seq(0.03, 0.70, length.out = 200),
  state    = c("2 Challenges (1st Inning)", "1 Challenge (1st Inning)", "1 Challenge (7th Inning)")
) |>
  mutate(
    dv = case_when(
      state == "2 Challenges (1st Inning)" ~ early_dv$dV_c2,
      state == "1 Challenge (1st Inning)"  ~ early_dv$dV_c1,
      state == "1 Challenge (7th Inning)"  ~ late_dv$dV_c1
    ),
    p_threshold = dv / (delta_re + dv)
  )

p5 <- ggplot(frontier_df, aes(x = delta_re, y = p_threshold, color = state)) +
  geom_line(linewidth = 1.1) +
  scale_color_manual(
    values = c("2 Challenges (1st Inning)" = blue_main,
               "1 Challenge (1st Inning)"  = accent,
               "1 Challenge (7th Inning)"  = ink_2),
    name = "Game & Challenge State"
  ) +
  scale_y_continuous(labels = percent_format(accuracy = 1), limits = c(0, 1)) +
  labs(
    title    = "Optimal 2026 ABS Challenge Threshold Frontier",
    subtitle = "Challenge only when predicted overturn probability exceeds the curve (p* = dV / (Delta RE + dV))",
    x        = "Count-Flip Run Swing (Delta RE)",
    y        = "Minimum Required Overturn Probability (p*)"
  ) +
  theme_ump() +
  theme(legend.position = "top")

ggsave(file.path(OUTPUT_DIR, "05_optimal_challenge_frontier.png"), p5,
       width = 9, height = 5.5, dpi = 300, bg = "white")

cat("Saved 5 trend & decision visuals to:", normalizePath(OUTPUT_DIR), "\n")