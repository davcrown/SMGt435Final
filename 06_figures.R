# 06_figures.R
# Paper figures, saved to output/.

source("R/common.R")
suppressPackageStartupMessages({ library(ggplot2); library(scales) })
has_repel <- requireNamespace("ggrepel", quietly = TRUE)

ink <- "#0b0b0b"; ink_2 <- "#52514e"; muted <- "#898781"; accent <- "#eb6834"; blue_main <- "#1c5cab"
theme_ump <- function() {
  theme_minimal(base_size = 11) +
    theme(plot.background  = element_rect(fill = "white", color = NA),
          panel.grid.minor = element_blank(),
          panel.grid.major = element_line(color = "#ecebe8", linewidth = 0.35),
          plot.title       = element_text(face = "bold", color = ink, size = 13.5),
          plot.subtitle    = element_text(color = ink_2, size = 9.5, margin = margin(b = 10)),
          plot.caption     = element_text(color = muted, size = 8, hjust = 0),
          axis.title       = element_text(color = ink_2, size = 9.5),
          axis.text        = element_text(color = muted, size = 8.5),
          legend.title     = element_text(color = ink, size = 9, face = "bold"),
          legend.text      = element_text(color = ink_2, size = 8.5),
          plot.title.position = "plot")
}
save_fig <- function(file, p, w, h) ggsave(file.path("output", file), p, width = w, height = h, dpi = 300, bg = "white")
side_panel <- function(stand) if_else(stand == "L", "Left-handed batters (inside = right)", "Right-handed batters (inside = left)")

pitches  <- readRDS(data_path("pitches_scored_2026.rds"))
dp_ump   <- readRDS(data_path("dp_value_table_ump_2026.rds"))
zone_ht  <- mean(pitches$strike_zone_top - pitches$strike_zone_bottom)
r_norm   <- BALL_RADIUS / zone_ht    # ball radius in normalized-height units
abs_rect <- function(color = "white", lw = 0.6)
  annotate("rect", xmin = -ABS_EDGE_X, xmax = ABS_EDGE_X, ymin = -r_norm, ymax = 1 + r_norm,
           fill = NA, color = color, linewidth = lw, linetype = "22")
zone_axes <- list(scale_y_continuous(breaks = c(0, 0.5, 1), labels = c("Bottom", "Middle", "Top")),
                  facet_wrap(~ panel))

# Umpire summary (umpires with 15+ games); borderline = within 2 in of the ABS edge
MIN_GAMES <- 15
ump_stats <- pitches |>
  mutate(is_borderline = abs(dist_edge) <= 2 / 12) |>
  group_by(hp_umpire) |>
  summarise(games          = n_distinct(game_id),
            miss_rate_all  = mean(ump_missed),
            miss_rate_edge = mean(ump_missed[is_borderline]),
            zone_bias      = mean(as.integer(orig_called_str) - as.integer(in_zone)),
            challenges     = sum(abs_challenged),
            overturn_rate  = if (challenges > 0) mean(abs_overturned[abs_challenged]) else NA_real_,
            .groups = "drop") |>
  filter(games >= MIN_GAMES)
label_umps <- ump_stats |>
  filter(miss_rate_edge >= quantile(miss_rate_edge, 0.95) | miss_rate_edge <= quantile(miss_rate_edge, 0.05) |
           abs(zone_bias) >= quantile(abs(zone_bias), 0.95))
add_labels <- function(p, color) {
  if (!has_repel) return(p)
  p + ggrepel::geom_text_repel(data = label_umps, aes(label = hp_umpire), size = 3, color = color,
                               box.padding = 0.35, max.overlaps = 15)
}

# --- Fig 1: umpire archetypes ----------------------------------------------------
p1 <- ggplot(ump_stats, aes(zone_bias, miss_rate_edge)) +
  geom_vline(xintercept = 0, linetype = "dashed", color = muted, linewidth = 0.6) +
  geom_hline(yintercept = mean(ump_stats$miss_rate_edge), linetype = "dotted", color = muted, linewidth = 0.6) +
  geom_point(aes(size = games, color = abs(zone_bias)), alpha = 0.85) +
  scale_color_gradient(low = blue_main, high = accent, guide = "none") +
  scale_size_continuous(range = c(2.2, 6), name = "Games Called") +
  scale_x_continuous(labels = percent_format(accuracy = 0.1, style_positive = "plus")) +
  scale_y_continuous(labels = percent_format(accuracy = 1)) +
  labs(title = "2026 MLB Umpire Tendencies: Zone Size Bias vs. Edge Miss Rate",
       subtitle = sprintf("Umpires with %d+ games | Edge = pitches within 2 inches of the ABS border", MIN_GAMES),
       x = "Directional Zone Bias (Called Strike % minus True ABS Strike %)\n<- Tighter Zone | Wider Zone ->",
       y = "Miss Rate on Borderline Pitches", caption = "Source: 2026 MLB Stats API via sabRmetrics") +
  theme_ump()
save_fig("01_umpire_archetypes.png", add_labels(p1, ink), 9.5, 6)

# --- Fig 2: overturn rate is a biased measure of accuracy --------------------------
r_val <- cor(ump_stats$miss_rate_all, ump_stats$overturn_rate, use = "complete.obs")
p2 <- ggplot(ump_stats, aes(miss_rate_all, overturn_rate)) +
  geom_smooth(method = "lm", formula = y ~ x, se = TRUE, color = blue_main, fill = "#cde2fb", linewidth = 0.8) +
  geom_point(aes(size = challenges), color = ink, alpha = 0.75) +
  scale_x_continuous(labels = percent_format(accuracy = 0.5)) +
  scale_y_continuous(labels = percent_format(accuracy = 1)) +
  scale_size_continuous(range = c(2, 6), name = "Challenges Faced") +
  labs(title = "Why Challenged-Only Overturn Rates Distort Umpire Accuracy",
       subtitle = sprintf("%s alignment between true miss rate and overturn rate (r = %.2f); challenges are a selected sample",
                          if (abs(r_val) < 0.3) "Weak" else if (abs(r_val) < 0.6) "Moderate" else "Strong", r_val),
       x = "True Miss Rate (All Taken Pitches)", y = "ABS Overturn Rate (Challenged Pitches Only)") +
  theme_ump()
save_fig("02_selection_bias_check.png", add_labels(p2, ink_2), 9, 5.8)

# --- Fig 3: where umpires disagree most --------------------------------------------
ump_models <- lapply(load_split("gam_ump"), `[[`, "model")
var_grid <- expand_grid(stand = c("L", "R"),
                        plate_x = seq(-1.4, 1.4, length.out = 70), norm_z = seq(-0.35, 1.35, length.out = 70),
                        hp_umpire = factor(as.character(ump_stats$hp_umpire), levels = levels(pitches$hp_umpire))) |>
  at_reference(pitches)
spatial_var <- var_grid |>
  mutate(p_ump = predict_p(ump_models, var_grid), panel = side_panel(stand)) |>
  group_by(panel, plate_x, norm_z) |>
  summarise(sd_miss = sd(p_ump), .groups = "drop")

p3 <- ggplot(spatial_var, aes(plate_x, norm_z, fill = sd_miss)) +
  geom_raster(interpolate = TRUE) +
  abs_rect(ink_2, 0.4) +
  annotate("rect", xmin = -ZONE_HALF_WIDTH, xmax = ZONE_HALF_WIDTH, ymin = 0, ymax = 1, fill = NA, color = ink, linewidth = 0.85) +
  scale_fill_gradientn(colours = c("#fcfcfb", "#fde0c5", "#f6a97a", "#eb6834", "#9e2a1c"),
                       labels = percent_format(accuracy = 0.5), name = "Between-Umpire\nSD of Miss Prob.") +
  coord_fixed(ratio = zone_ht, xlim = c(-1.4, 1.4), ylim = c(-0.35, 1.35), expand = FALSE) +
  zone_axes +
  scale_x_continuous(breaks = c(-1, -0.708, 0, 0.708, 1), labels = c("-1.0", "Edge", "0", "Edge", "1.0")) +
  labs(title = "Where Umpire Scouting Matters Most",
       subtitle = "Between-umpire SD in predicted miss probability, from umpire-specific HGAMs fit per batter side\n(RHP, 0-0, avg. movement). Catcher's view.",
       x = "Horizontal location (ft from center of plate)", y = "Height within batter's ABS zone") +
  theme_ump() + theme(panel.grid = element_blank(), panel.spacing = unit(1.5, "lines"))
save_fig("03_spatial_umpire_variance.png", p3, 12, 6.2)

# --- Fig 4: count bias on borderline pitches ------------------------------------------
count_trends <- pitches |>
  filter(abs(dist_edge) <= 2 / 12) |>
  mutate(count_str = factor(paste0(balls, "-", strikes),
                            levels = c("0-0", "1-0", "2-0", "3-0", "0-1", "1-1", "2-1", "3-1", "0-2", "1-2", "2-2", "3-2"))) |>
  group_by(count_str) |>
  summarise(`False Strike (Expanded Zone)` = mean(orig_called_str & !in_zone),
            `False Ball (Shrunk Zone)`     = mean(!orig_called_str & in_zone), .groups = "drop") |>
  pivot_longer(-count_str, names_to = "error_type", values_to = "rate")

p4 <- ggplot(count_trends, aes(count_str, rate, fill = error_type)) +
  geom_col(position = "dodge", width = 0.72) +
  scale_fill_manual(values = c("False Strike (Expanded Zone)" = accent, "False Ball (Shrunk Zone)" = blue_main),
                    name = "Error Type") +
  scale_y_continuous(labels = percent_format(accuracy = 1)) +
  labs(title = "League-Wide Count Bias on Borderline Pitches (Within 2\" of ABS Edge)",
       subtitle = "Share of borderline taken pitches called wrong, by error direction and count",
       x = "Ball-Strike Count", y = "Error Rate on Borderline Pitches") +
  theme_ump() + theme(legend.position = "top")
save_fig("04_count_bias_trends.png", p4, 9.5, 5.4)

# --- Fig 5: optimal challenge threshold -------------------------------------------------
# Challenge iff p * (Delta RE + V_keep) + (1 - p) * V_lose > V_keep, i.e.
# p > dV / (Delta RE + dV), where dV is the value of the challenge at stake.
T_max    <- max(dp_ump$pitches_remaining)
early_dv <- dp_ump |> filter(pitches_remaining == T_max)
late_dv  <- dp_ump |> filter(pitches_remaining == round(T_max * 0.25))
states   <- c("2 Challenges (1st Inning)" = early_dv$dV_c2, "1 Challenge (1st Inning)" = early_dv$dV_c1,
              "1 Challenge (7th Inning)"  = late_dv$dV_c1)
frontier_df <- expand_grid(delta_re = seq(0.03, 0.70, length.out = 200), state = names(states)) |>
  mutate(p_threshold = states[state] / (delta_re + states[state]))

p5 <- ggplot(frontier_df, aes(delta_re, p_threshold, color = state)) +
  geom_line(linewidth = 1.1) +
  scale_color_manual(values = setNames(c(blue_main, accent, ink_2), names(states)), name = "Game & Challenge State") +
  scale_y_continuous(labels = percent_format(accuracy = 1), limits = c(0, 1)) +
  labs(title = "Optimal 2026 ABS Challenge Threshold Frontier",
       subtitle = "Challenge only when predicted overturn probability exceeds the curve (p* = dV / (Delta RE + dV))",
       x = "Count-Flip Run Swing (Delta RE)", y = "Minimum Required Overturn Probability (p*)") +
  theme_ump() + theme(legend.position = "top")
save_fig("05_optimal_challenge_frontier.png", p5, 9, 5.5)

# --- Fig 6: effective called zone by batter side ------------------------------------------
cs_models <- lapply(load_split("gam_called_strike"), `[[`, "model")
grid <- expand_grid(stand = c("L", "R"), plate_x = seq(-1.5, 1.5, length.out = 121),
                    norm_z = seq(-0.5, 1.5, length.out = 121)) |>
  at_reference(pitches)
grid <- grid |> mutate(p_strike = predict_p(cs_models, grid), panel = side_panel(stand))

p6 <- ggplot(grid, aes(plate_x, norm_z)) +
  geom_raster(aes(fill = p_strike), interpolate = TRUE) +
  geom_contour(aes(z = p_strike), breaks = 0.5, color = "black", linewidth = 0.9) +
  abs_rect() +
  scale_fill_gradient(low = "#f4f1ea", high = blue_main, labels = percent, name = "P(called\nstrike)") +
  coord_fixed(ratio = zone_ht, expand = FALSE) +
  zone_axes +
  scale_x_continuous(breaks = c(-1, -0.5, 0, 0.5, 1)) +
  labs(title = "Effective Called-Strike Zone by Batter Side (2026)",
       subtitle = "Black line: 50% called-strike contour (umpire's original call), fit separately for LHB and RHB. Dashed: ABS zone.\nRHP, 0-0 count, league-average movement. Catcher's view.",
       x = "Horizontal location (ft from center of plate)", y = "Height within batter's zone") +
  theme_minimal(base_size = 11) +
  theme(panel.grid = element_blank(), plot.title = element_text(face = "bold"),
        plot.title.position = "plot", panel.spacing = unit(1.5, "lines"))
save_fig("06_zone_by_batter_side.png", p6, 10, 5.6)

cat("Saved 6 figures to", normalizePath("output"), "\n")
