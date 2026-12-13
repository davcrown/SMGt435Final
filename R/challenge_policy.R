# R/challenge_policy.R
# Replays threshold challenge policies on real held-out team-games, in pitch
# order, under the 2026 rule (two challenges; a successful challenge is kept).
# Sourced by 05_challenge_decisions.R and 07_extreme_umpires.R.

# Lays the held-out pitches out as a team-game x position matrix.
#   tg_id:  team-game index (1..n) of each pitch, pitches already in game order
#   missed: 1 if the umpire's call was wrong; strike: TRUE for a called strike
team_game_layout <- function(tg_id, missed, strike) {
  pos  <- ave(seq_along(tg_id), tg_id, FUN = seq_along)
  n_tg <- max(tg_id); L <- max(pos)
  to_seq <- function(v, fill) { M <- matrix(fill, n_tg, L); M[cbind(tg_id, pos)] <- v; M }
  list(n_tg = n_tg, L = L, to_seq = to_seq,
       MISS = to_seq(missed, 0), STRIKE = to_seq(as.integer(strike), 0))
}

# Challenge whenever p >= tau while a challenge is left. Returns team-game x
# tau matrices of challenges used and correct (overall and on called strikes).
run_policy <- function(tgs, p, taus) {
  P  <- tgs$to_seq(p, -Inf)
  ch <- matrix(2L, tgs$n_tg, length(taus))
  used <- hits <- used_str <- hits_str <- matrix(0, tgs$n_tg, length(taus))
  for (j in seq_len(tgs$L)) {
    go  <- outer(P[, j], taus, ">=") & ch > 0
    hit <- go & tgs$MISS[, j] == 1
    used <- used + go; hits <- hits + hit
    used_str <- used_str + go * tgs$STRIKE[, j]; hits_str <- hits_str + hit * tgs$STRIKE[, j]
    ch <- ch - (go & !hit)
  }
  list(used = used, hits = hits, used_str = used_str, hits_str = hits_str)
}
