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
chal     <- readRDS(data_path("challenge_eval_2026.rds"))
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
ump_models <- lapply(load_split("cs_ump"), `[[`, "model")
var_grid <- expand_grid(stand = c("L", "R"),
                        plate_x = seq(-1.4, 1.4, length.out = 70), norm_z = seq(-0.35, 1.35, length.out = 70),
                        hp_umpire = factor(as.character(ump_stats$hp_umpire), levels = levels(pitches$hp_umpire))) |>
  at_reference(pitches)
spatial_var <- var_grid |>
  mutate(p_ump = predict_p(ump_models, var_grid), panel = side_panel(stand)) |>
  group_by(panel, plate_x, norm_z) |>
  summarise(sd_strike = sd(p_ump), .groups = "drop")

p3 <- ggplot(spatial_var, aes(plate_x, norm_z, fill = sd_strike)) +
  geom_raster(interpolate = TRUE) +
  abs_rect(ink_2, 0.4) +
  annotate("rect", xmin = -ZONE_HALF_WIDTH, xmax = ZONE_HALF_WIDTH, ymin = 0, ymax = 1, fill = NA, color = ink, linewidth = 0.85) +
  scale_fill_gradientn(colours = c("#fcfcfb", "#fde0c5", "#f6a97a", "#eb6834", "#9e2a1c"),
                       labels = percent_format(accuracy = 0.5), name = "Between-Umpire\nSD of P(strike)") +
  coord_fixed(ratio = zone_ht, xlim = c(-1.4, 1.4), ylim = c(-0.35, 1.35), expand = FALSE) +
  zone_axes +
  scale_x_continuous(breaks = c(-1, -0.708, 0, 0.708, 1), labels = c("-1.0", "Edge", "0", "Edge", "1.0")) +
  labs(title = "Where Umpire Scouting Matters Most",
       subtitle = "Between-umpire SD in predicted called-strike probability, from umpire-specific HGAMs fit per batter side\n(RHP, 0-0, avg. movement). Catcher's view.",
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

# --- Fig 5: challenge success vs challenges used -------------------------------------------
info_labels <- c(league = "League-average zone", ump = "Umpire-specific zone")
info_cols   <- c("League-average zone" = blue_main, "Umpire-specific zone" = accent)
# Below some threshold, usage stops rising (teams burn their challenges on long
# shots), so keep only the part of each curve where usage rises as tau falls
curve_head  <- chal$curves |> filter(sigma == chal$sigma_head) |>
  group_by(info) |> arrange(desc(tau), .by_group = TRUE) |>
  filter(challenges == cummax(challenges)) |> ungroup() |>
  mutate(info = info_labels[info])
p5 <- ggplot(curve_head, aes(challenges, success, color = info)) +
  geom_vline(xintercept = chal$usage_actual, linetype = "dashed", color = muted, linewidth = 0.5) +
  geom_path(linewidth = 1) +
  geom_point(data = chal$actual, aes(challenges, success), inherit.aes = FALSE, color = ink, size = 3) +
  annotate("text", x = chal$actual$challenges, y = chal$actual$success, label = "  Teams' real challenges",
           hjust = 0, vjust = 1.6, size = 3.2, color = ink) +
  scale_color_manual(values = info_cols, name = NULL) +
  scale_y_continuous(labels = percent_format(accuracy = 1)) +
  labs(title = "Challenge Success Rate vs. Challenges Used (Held-Out Games)",
       subtitle = sprintf("Threshold policies under the 2026 rule, perception error %.2f in. Dashed line: teams' real usage.",
                          chal$sigma_head),
       x = "Challenges per team-game", y = "Share of challenges overturned") +
  theme_ump() + theme(legend.position = "top")
save_fig("05_challenge_success_curve.png", p5, 9, 5.5)

# --- Fig 6: effective called zone by batter side ------------------------------------------
cs_models <- lapply(load_split("cs_league"), `[[`, "model")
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

# --- Fig 7: value of umpire information by perception error ------------------------------
gain <- chal$matched |> filter(info == "ump") |>
  mutate(usage = if_else(usage_target == 2, "2 challenges per team-game",
                         sprintf("Teams' real usage (%.2f per team-game)", chal$usage_actual)))
p7 <- ggplot(gain, aes(sigma, d_success)) +
  geom_hline(yintercept = 0, color = muted, linewidth = 0.5) +
  geom_vline(xintercept = chal$sigma_head, linetype = "dashed", color = muted, linewidth = 0.5) +
  geom_ribbon(aes(ymin = d_success_lo, ymax = d_success_hi), fill = "#fde0c5", alpha = 0.8) +
  geom_line(color = accent, linewidth = 1) + geom_point(color = accent, size = 2) +
  facet_wrap(~ usage) +
  scale_y_continuous(labels = percent_format(accuracy = 0.1, style_positive = "plus")) +
  labs(title = "Gain in Challenge Success From Umpire-Specific Information",
       subtitle = "Umpire-specific minus league-average success rate at matched usage, 95% game-bootstrap interval.\nDashed line: perception error implied by teams' real success rate.",
       x = "Perception error, SD (inches)", y = "Change in success rate") +
  theme_ump()
save_fig("07_umpire_gain_by_sigma.png", p7, 10, 5)

# --- Fig 8: where to challenge -------------------------------------------------------------
map_df <- chal$map |> mutate(panel = paste0(side_panel(stand), ": ", tolower(call)))
league_map <- map_df |> filter(who == "league")
contours <- map_df |> mutate(line = c(league = "League average", widest = "Widest-zone umpire",
                                      tightest = "Tightest-zone umpire")[who])
p8 <- ggplot(league_map, aes(plate_x, norm_z)) +
  geom_raster(aes(fill = p_overturn), interpolate = TRUE) +
  geom_contour(data = contours, aes(z = p_overturn, color = line), breaks = chal$tau_head, linewidth = 0.8) +
  abs_rect(ink_2, 0.4) +
  scale_fill_gradient(low = "#f4f1ea", high = accent, labels = percent, name = "P(overturn),\nleague") +
  scale_color_manual(values = c("League average" = ink, "Widest-zone umpire" = blue_main,
                                "Tightest-zone umpire" = "#2a9d5c"), name = "Challenge boundary") +
  coord_fixed(ratio = zone_ht, expand = FALSE) +
  scale_y_continuous(breaks = c(0, 0.5, 1), labels = c("Bottom", "Middle", "Top")) +
  facet_wrap(~ panel, ncol = 2) +
  labs(title = "Where a Team Should Challenge",
       subtitle = sprintf("P(overturn) by where the team saw the pitch, perception error %.2f in (RHP, 0-0, avg. movement).\nLines: challenge boundary at the real-usage threshold (%.0f%%). Dashed box: ABS zone. Catcher's view.",
                          chal$sigma_head, 100 * chal$tau_head),
       x = "Seen horizontal location (ft from center of plate)", y = "Seen height within batter's zone") +
  theme_minimal(base_size = 11) +
  theme(panel.grid = element_blank(), plot.title = element_text(face = "bold"), legend.position = "right",
        plot.title.position = "plot", panel.spacing = unit(1.2, "lines"))
save_fig("08_where_to_challenge.png", p8, 11, 9)

cat("Saved 7 figures to", normalizePath("output"), "\n")
