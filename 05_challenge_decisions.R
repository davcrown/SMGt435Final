# 05_challenge_decisions.R
# Which pitches should a team challenge, and does umpire-specific information
# help it choose?
#
# 1. Perception model. A team sees the umpire's call C and the pitch's location
#    with error: x_seen = x_true + e, e ~ N(0, sigma^2) in each direction (inches).
#    Its belief that the call is wrong is
#      P(overturn | x_seen, C) = sum over true locations x of
#        1{ABS(x) != C} * prior(x) * P(C | x, umpire) * phi((x_seen - x) / sigma),
#    normalized. P(C | x) comes from the league-average or the umpire-specific
#    called-strike model, so the two information sets differ only there.
# 2. Policy. In each held-out team-game, in real pitch order, the team challenges
#    a call against it when P(overturn) >= tau, under the 2026 rule (two
#    challenges, a successful challenge is kept). Every challenge is scored with
#    whether the umpire really missed.
# 3. Comparison at matched usage: the thresholds are set so each information set
#    uses the same number of challenges per team-game (teams' real usage, and 2),
#    and we compare correct challenges and success rates with a game bootstrap.
# 4. sigma is unknown, so results are reported over a grid. The headline sigma is
#    the one at which the league-average policy, at teams' real usage, matches
#    teams' real success rate.

source("R/common.R")

pitches <- readRDS(data_path("pitches_scored_2026.rds"))
train   <- pitches |> filter(!is_test)
test    <- pitches |> filter(is_test) |> arrange(game_id, event_index, play_index)

SIGMAS  <- c(0.5, 1, 1.5, 2, 3, 4)            # perception error SD, inches
GRID_X  <- seq(-1.8, 1.8, by = 0.02)          # true horizontal location (ft)
GRID_Z  <- seq(-0.8, 1.8, by = 0.02)          # true height within the batter's zone
LAT     <- expand_grid(dx = seq(-3.5, 3.5, by = 0.175), dz = seq(-3.5, 3.5, by = 0.175)) |>
  mutate(phi = dnorm(dx) * dnorm(dz))         # candidate offsets, in units of sigma
TAUS    <- seq(0.01, 0.99, by = 0.005)        # challenge thresholds
CHUNK   <- 800
B       <- 1000
umps    <- levels(pitches$hp_umpire)

mods <- list(league = lapply(load_split("cs_league"), `[[`, "model"),
             ump    = lapply(load_split("cs_ump"),    `[[`, "model"))
predict_link <- function(m, nd) as.numeric(predict(m, nd, type = "link"))

# --- Surfaces on the true-location grid, at reference conditions ----------------------
# The models are additive in location and everything else, so a pitch's
# log-odds at any location is the reference surface plus a pitch-specific offset.
to_matrix <- function(v) matrix(v, nrow = length(GRID_X), ncol = length(GRID_Z), byrow = TRUE)
grid_df   <- expand_grid(plate_x = GRID_X, norm_z = GRID_Z)
surf <- list()
for (side in c("L", "R")) {
  ref_grid <- at_reference(grid_df, pitches)
  surf[[side]]$league <- to_matrix(predict_link(mods$league[[side]], ref_grid))
  ua <- array(NA_real_, dim = c(length(umps), length(GRID_X), length(GRID_Z)))
  for (u in seq_along(umps))
    ua[u, , ] <- to_matrix(predict_link(mods$ump[[side]],
                                        mutate(ref_grid, hp_umpire = factor(umps[u], levels = umps))))
  surf[[side]]$ump <- ua
  # Prior: where taken pitches cross the plate (training games, this batter side)
  set.seed(2026)
  tr <- train |> filter(stand == side) |> slice_sample(n = 50000)
  kd <- MASS::kde2d(tr$plate_x, tr$norm_z, n = c(length(GRID_X), length(GRID_Z)),
                    lims = c(range(GRID_X), range(GRID_Z)))$z
  surf[[side]]$prior <- kd + 1e-3 * max(kd)
  cat("Surfaces ready for", side, "HB\n")
}

# Pitch-specific offsets: log-odds at the pitch's own covariates minus the
# reference, both evaluated at the zone center
center     <- test |> mutate(plate_x = 0, norm_z = 0.5)
center_ref <- at_reference(center, pitches)
offset_of  <- function(m) {
  o <- numeric(nrow(test))
  for (side in c("L", "R")) {
    i <- test$stand == side
    o[i] <- predict_link(m[[side]], center[i, ]) - predict_link(m[[side]], center_ref[i, ])
  }
  o
}
test$off_league <- offset_of(mods$league)
test$off_ump    <- offset_of(mods$ump)

# --- Posterior P(overturn | seen location, call) ------------------------------------------
grid_pos <- function(v, grid) {
  f <- (pmin(pmax(v, grid[1]), grid[length(grid)]) - grid[1]) / (grid[2] - grid[1])
  i <- pmin(floor(f), length(grid) - 2)
  list(i = i + 1, w = f - i)
}
bilinear <- function(get, ix, iz)
  (1 - ix$w) * (1 - iz$w) * get(ix$i, iz$i) + ix$w * (1 - iz$w) * get(ix$i + 1, iz$i) +
  (1 - ix$w) * iz$w * get(ix$i, iz$i + 1) + ix$w * iz$w * get(ix$i + 1, iz$i + 1)
abs_call <- function(x, z, zb, zt) abs(x) <= ABS_EDGE_X & z >= zb - BALL_RADIUS & z <= zt + BALL_RADIUS
edge_dist <- function(x, z, zb, zt) {   # signed distance to the ABS border (ft), negative inside
  dx <- abs(x) - ABS_EDGE_X
  dz <- pmax(z - (zt + BALL_RADIUS), (zb - BALL_RADIUS) - z)
  if_else(dx <= 0 & dz <= 0, pmax(dx, dz), sqrt(pmax(dx, 0)^2 + pmax(dz, 0)^2))
}

# d: one batter side's pitches with x_seen, z_seen, zone limits, call, offsets, umpire index
posterior_chunk <- function(d, side, sigma_ft) {
  K <- nrow(LAT); n <- nrow(d); g <- rep(seq_len(n), each = K)
  x  <- d$x_seen[g] + sigma_ft * rep(LAT$dx, n)
  z  <- d$z_seen[g] + sigma_ft * rep(LAT$dz, n)
  zb <- d$zb[g]; zt <- d$zt[g]
  ix <- grid_pos(x, GRID_X); iz <- grid_pos((z - zb) / (zt - zb), GRID_Z)
  s  <- surf[[side]]
  strike <- d$strike[g]
  wrong  <- abs_call(x, z, zb, zt) != strike
  w0     <- rep(LAT$phi, n) * bilinear(\(a, b) s$prior[cbind(a, b)], ix, iz)
  lik <- function(eta) { p <- plogis(eta); if_else(strike, p, 1 - p) }
  L_league <- lik(bilinear(\(a, b) s$league[cbind(a, b)], ix, iz) + d$off_league[g])
  u        <- d$u[g]
  L_ump    <- lik(bilinear(\(a, b) s$ump[cbind(u, a, b)], ix, iz) + d$off_ump[g])
  post <- function(L) { w <- w0 * L; as.numeric(rowsum(w * wrong, g) / rowsum(w, g)) }
  cbind(league = post(L_league), ump = post(L_ump))
}

# Perception errors: one standard-normal draw per pitch, scaled by each sigma
set.seed(2026)
eps <- cbind(x = rnorm(nrow(test)), z = rnorm(nrow(test)))

challenge_probs <- function(sigma_in, data = test, e = eps) {
  sigma_ft <- sigma_in / 12
  d <- data |> transmute(stand, x_seen = plate_x + sigma_ft * e[, "x"], z_seen = plate_z + sigma_ft * e[, "z"],
                         zb = strike_zone_bottom, zt = strike_zone_top, strike = orig_called_str,
                         off_league, off_ump, u = match(as.character(hp_umpire), umps))
  # If no candidate location on the +/-3.5 sigma lattice crosses the ABS border
  # (beyond 3.5 * sqrt(2) sigma), the posterior is exactly 0 or 1
  seen_wrong <- abs_call(d$x_seen, d$z_seen, d$zb, d$zt) != d$strike
  out  <- cbind(league = as.numeric(seen_wrong), ump = as.numeric(seen_wrong))
  near <- abs(edge_dist(d$x_seen, d$z_seen, d$zb, d$zt)) <= 5 * sigma_ft
  for (side in c("L", "R")) {
    idx <- which(near & d$stand == side)
    for (ch in split(idx, ceiling(seq_along(idx) / CHUNK)))
      out[ch, ] <- posterior_chunk(d[ch, ], side, sigma_ft)
  }
  out
}

# --- Policy evaluation on real held-out team-games ---------------------------------------
tg_key <- paste(test$game_id, test$chal_team_id, sep = "_")
tg_id  <- match(tg_key, unique(tg_key))
tg_game <- test$game_id[match(seq_len(max(tg_id)), tg_id)]
pos    <- ave(seq_along(tg_id), tg_id, FUN = seq_along)
n_tg   <- max(tg_id); L <- max(pos)
to_seq <- function(v, fill) { M <- matrix(fill, n_tg, L); M[cbind(tg_id, pos)] <- v; M }
MISS   <- to_seq(test$ump_missed, 0)
STRIKE <- to_seq(as.integer(test$orig_called_str), 0)

# Threshold policy with the rule's cap; returns per-team-game counts for every tau
run_policy <- function(p) {
  P  <- to_seq(p, -Inf)
  K  <- length(TAUS)
  ch <- matrix(2L, n_tg, K)
  used <- hits <- used_str <- hits_str <- matrix(0, n_tg, K)
  for (j in seq_len(L)) {
    go  <- outer(P[, j], TAUS, ">=") & ch > 0
    hit <- go & MISS[, j] == 1
    used <- used + go; hits <- hits + hit
    used_str <- used_str + go * STRIKE[, j]; hits_str <- hits_str + hit * STRIKE[, j]
    ch <- ch - (go & !hit)
  }
  list(used = used, hits = hits, used_str = used_str, hits_str = hits_str)
}

# Per-team-game counts at the threshold that gives mean usage U (linear
# interpolation between neighbouring thresholds)
at_usage <- function(res, U) {
  mu <- colMeans(res$used)
  j  <- max(which(mu >= U))
  if (j == length(TAUS) || mu[j] == U) w <- 0 else w <- (mu[j] - U) / (mu[j] - mu[j + 1])
  k  <- min(j + 1, length(TAUS))
  mix <- function(M) (1 - w) * M[, j] + w * M[, k]
  list(tau = (1 - w) * TAUS[j] + w * TAUS[k], used = mix(res$used), hits = mix(res$hits),
       used_str = mix(res$used_str), hits_str = mix(res$hits_str))
}

# Teams' real challenges in the held-out games
actual <- test |> mutate(tg = tg_id) |> group_by(tg) |>
  summarise(used = sum(abs_challenged), hits = sum(abs_challenged & abs_overturned),
            used_str = sum(abs_challenged & orig_called_str),
            hits_str = sum(abs_challenged & abs_overturned & orig_called_str), .groups = "drop") |>
  arrange(tg)
stopifnot(nrow(actual) == n_tg)
U_ACTUAL <- mean(actual$used)
SUCCESS_ACTUAL <- sum(actual$hits) / sum(actual$used)
cat(sprintf("Held-out: %d team-games; teams used %.2f challenges per team-game, %.1f%% overturned\n",
            n_tg, U_ACTUAL, 100 * SUCCESS_ACTUAL))

summarise_policy <- function(a) tibble(tau = a$tau %||% NA_real_, challenges = mean(a$used),
  correct = mean(a$hits), success = sum(a$hits) / sum(a$used),
  share_strikes = sum(a$used_str) / sum(a$used),
  success_strikes = sum(a$hits_str) / sum(a$used_str),
  success_balls = (sum(a$hits) - sum(a$hits_str)) / (sum(a$used) - sum(a$used_str)))

# Game bootstrap of (a minus b): correct challenges per team-game and success rate
boot_diff <- function(a, b, seed = 2026) {
  agg <- function(v) rowsum(v, tg_game)[, 1]
  ha <- agg(a$hits); ua <- agg(a$used); hb <- agg(b$hits); ub <- agg(b$used); nt <- agg(rep(1, n_tg))
  set.seed(seed)
  bs <- replicate(B, { g <- sample(length(nt), replace = TRUE)
    c(sum(ha[g] - hb[g]) / sum(nt[g]), sum(ha[g]) / sum(ua[g]) - sum(hb[g]) / sum(ub[g])) })
  tibble(d_correct = sum(ha - hb) / sum(nt),
         d_correct_lo = quantile(bs[1, ], 0.025), d_correct_hi = quantile(bs[1, ], 0.975),
         d_success = sum(ha) / sum(ua) - sum(hb) / sum(ub),
         d_success_lo = quantile(bs[2, ], 0.025), d_success_hi = quantile(bs[2, ], 0.975))
}

evaluate_sigma <- function(sigma_in) {
  t0 <- Sys.time()
  p   <- challenge_probs(sigma_in)
  res <- list(league = run_policy(p[, "league"]), ump = run_policy(p[, "ump"]))
  curve <- lapply(names(res), \(src) tibble(sigma = sigma_in, info = src, tau = TAUS,
    challenges = colMeans(res[[src]]$used), correct = colMeans(res[[src]]$hits),
    success = colSums(res[[src]]$hits) / pmax(colSums(res[[src]]$used), 1))) |> bind_rows()
  matched <- lapply(c(actual = U_ACTUAL, two = 2), \(U) {
    a <- lapply(res, at_usage, U = U)
    bind_rows(summarise_policy(a$league) |> mutate(info = "league"),
              summarise_policy(a$ump)    |> mutate(info = "ump")) |>
      mutate(sigma = sigma_in, usage_target = U) |>
      bind_cols(boot_diff(a$ump, a$league)[rep(1, 2), ])
  }) |> bind_rows()
  # League-average policy vs teams' real challenges, at teams' real usage
  vs_actual <- boot_diff(at_usage(res$league, U_ACTUAL), as.list(actual)) |> mutate(sigma = sigma_in)
  cat(sprintf("sigma = %.2f in: league %.1f%%, umpire %.1f%% success at real usage (%.1f s)\n", sigma_in,
              100 * matched$success[1], 100 * matched$success[2], as.numeric(difftime(Sys.time(), t0, units = "secs"))))
  list(p = p, curve = curve, matched = matched, vs_actual = vs_actual)
}

grid_runs <- lapply(SIGMAS, evaluate_sigma); names(grid_runs) <- SIGMAS
matched   <- bind_rows(unname(lapply(grid_runs, `[[`, "matched")))

# Headline sigma: league-average success at real usage equals teams' real success
lg <- matched |> filter(info == "league", usage_target == U_ACTUAL) |> arrange(sigma)
sigma_star <- tryCatch(uniroot(\(s) approx(lg$sigma, lg$success, s)$y - SUCCESS_ACTUAL, range(lg$sigma))$root,
                       error = function(e) NA_real_)
if (is.na(sigma_star)) {
  warning("Teams' real success rate is outside the sigma grid's range; using sigma = 2 in as the headline.")
  sigma_head <- 2
} else sigma_head <- round(sigma_star, 2)
cat(sprintf("Implied perception error: sigma = %s in\n", format(sigma_head)))
head_run <- evaluate_sigma(sigma_head)

matched_all <- bind_rows(c(lapply(grid_runs, `[[`, "matched"), list(head_run$matched))) |> distinct(sigma, info, usage_target, .keep_all = TRUE) |> arrange(sigma)
curves      <- bind_rows(c(lapply(grid_runs, `[[`, "curve"), list(head_run$curve))) |> distinct()
vs_actual   <- bind_rows(c(lapply(grid_runs, `[[`, "vs_actual"), list(head_run$vs_actual))) |> distinct()

cat("\n== Matched-usage comparison (umpire-specific minus league-average) ==\n")
print(matched_all |> mutate(across(where(is.numeric), \(x) round(x, 4))), width = Inf, n = Inf)
cat("\n== League-average policy minus teams' real challenges, at real usage ==\n")
print(vs_actual |> mutate(across(where(is.numeric), \(x) round(x, 4))), width = Inf)

# --- Where to challenge: P(overturn) over seen locations at reference conditions -------
# Average zone limits; league model and the umpires with the widest and tightest
# called zone near the ABS border (by their mean called-strike probability within
# 2 in of the border, at reference conditions).
zb0 <- mean(pitches$strike_zone_bottom); zt0 <- mean(pitches$strike_zone_top)
ring <- abs(edge_dist(grid_df$plate_x, zb0 + grid_df$norm_z * (zt0 - zb0), zb0, zt0)) <= 2 / 12
map_grid <- expand_grid(stand = c("L", "R"), call = c("Called strike", "Called ball"),
                        plate_x = seq(-1.3, 1.3, by = 0.02), norm_z = seq(-0.4, 1.4, by = 0.02))
ring_m <- to_matrix(ring)
example_umps <- lapply(c(L = "L", R = "R"), \(side) {
  ring_rate <- apply(surf[[side]]$ump, 1, \(m) mean(plogis(m[ring_m])))
  c(widest = umps[which.max(ring_rate)], tightest = umps[which.min(ring_rate)])
})
map_rows <- lapply(c("league", "widest", "tightest"), \(which_ump) {
  d <- map_grid |> mutate(plate_z = zb0 + norm_z * (zt0 - zb0), strike_zone_bottom = zb0, strike_zone_top = zt0,
                          orig_called_str = call == "Called strike", off_league = 0, off_ump = 0,
                          hp_umpire = if (which_ump == "league") umps[1] else
                            vapply(as.character(stand), \(s) example_umps[[s]][[which_ump]], character(1)))
  p <- challenge_probs(sigma_head, d, cbind(x = rep(0, nrow(d)), z = rep(0, nrow(d))))
  d |> transmute(stand, call, plate_x, norm_z, who = which_ump,
                 umpire = if (which_ump == "league") "League average" else hp_umpire,
                 p_overturn = if (which_ump == "league") p[, "league"] else p[, "ump"])
}) |> bind_rows()
tau_head <- head_run$matched |> filter(info == "league", usage_target == U_ACTUAL) |> pull(tau)

# Held-out pitches with both challenge probabilities at the headline sigma
test_scored <- test |> mutate(p_chal_league = head_run$p[, "league"], p_chal_ump = head_run$p[, "ump"],
                              tg = tg_id)
# Probabilities at every sigma on the grid, for per-umpire analyses (07)
for (sg in names(grid_runs)) {
  test_scored[[paste0("p_league_s", sg)]] <- grid_runs[[sg]]$p[, "league"]
  test_scored[[paste0("p_ump_s", sg)]]    <- grid_runs[[sg]]$p[, "ump"]
}

saveRDS(list(sigmas = SIGMAS, sigma_head = sigma_head, sigma_star = sigma_star,
             usage_actual = U_ACTUAL, success_actual = SUCCESS_ACTUAL,
             actual = summarise_policy(as.list(actual)) |> mutate(info = "teams"),
             matched = matched_all, vs_actual = vs_actual, curves = curves,
             map = map_rows, tau_head = tau_head, example_umps = example_umps, n_team_games = n_tg),
        data_path("challenge_eval_2026.rds"))
saveRDS(test_scored, data_path("challenge_scored_2026.rds"))
