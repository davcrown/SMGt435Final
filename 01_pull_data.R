# 01_pull_data.R
# Downloads every 2026 regular-season pitch (MLB Stats API, via sabRmetrics)
# and the home-plate umpire of each game. Both are cached in data/.

library(sabRmetrics)
library(parallel)
library(jsonlite)
library(dplyr)

dir.create("data", showWarnings = FALSE)

STATSAPI_FILE <- "data/statsapi_2026.rds"
UMPIRE_FILE   <- "data/umpires_2026.rds"

# 1. Pull 2026 pitch, play, event, and ABS data via sabRmetrics (cached)
if (file.exists(STATSAPI_FILE)) {
  data_2026 <- readRDS(STATSAPI_FILE)
} else {
  cl <- makeCluster(max(1, detectCores() - 1))
  data_2026 <- download_statsapi(
    start_date = "2026-03-25",
    end_date   = "2026-09-27",
    cl         = cl
  )
  stopCluster(cl)
  saveRDS(data_2026, STATSAPI_FILE)
}

# 2. Pull Home Plate Umpire for each game from the MLB Stats API boxscore.
# Requests run sequentially with retries: the earlier parallel version was
# throttled and silently returned NA for ~74% of games.
fetch_hp_umpire <- function(gid, max_tries = 5) {
  url <- sprintf("https://statsapi.mlb.com/api/v1/game/%s/boxscore", gid)
  for (attempt in seq_len(max_tries)) {
    res <- tryCatch(jsonlite::fromJSON(url, simplifyDataFrame = TRUE),
                    error = function(e) NULL)
    if (!is.null(res)) {
      off <- res$officials
      hp  <- if (is.data.frame(off)) off[off$officialType == "Home Plate", ] else NULL
      if (!is.null(hp) && nrow(hp) > 0) {
        return(data.frame(
          game_id      = gid,
          hp_umpire_id = hp$official$id[1],
          hp_umpire    = hp$official$fullName[1],
          stringsAsFactors = FALSE
        ))
      }
      break  # valid response but no HP umpire listed: retrying won't help
    }
    Sys.sleep(2^attempt)  # back off before retrying
  }
  data.frame(game_id = gid, hp_umpire_id = NA_integer_, hp_umpire = NA_character_)
}

game_ids <- unique(data_2026$game$game_id)

# Only (re)fetch games that are missing or have no umpire yet
umpires_2026 <- if (file.exists(UMPIRE_FILE)) readRDS(UMPIRE_FILE) else
  data.frame(game_id = integer(), hp_umpire_id = integer(), hp_umpire = character())
have <- umpires_2026$game_id[!is.na(umpires_2026$hp_umpire)]
todo <- setdiff(game_ids, have)
cat("Fetching HP umpire for", length(todo), "games\n")

new_rows <- lapply(seq_along(todo), function(i) {
  if (i %% 100 == 0) cat("  ", i, "/", length(todo), "\n")
  Sys.sleep(0.1)
  fetch_hp_umpire(todo[i])
})

umpires_2026 <- bind_rows(
  umpires_2026 |> filter(game_id %in% have),
  bind_rows(new_rows)
) |>
  distinct(game_id, .keep_all = TRUE)

n_missing <- sum(is.na(umpires_2026$hp_umpire)) + length(setdiff(game_ids, umpires_2026$game_id))
saveRDS(umpires_2026, UMPIRE_FILE)
if (n_missing > 0) {
  warning(n_missing, " games still have no HP umpire. Re-run this script to retry them.")
} else {
  cat("All", length(game_ids), "games have an HP umpire.\n")
}
