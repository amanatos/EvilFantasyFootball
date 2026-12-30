]# =============================================================================
# Build the all-time History boards (run once, not part of the app)
#
# Scores every season from 1999 through last season with the same formula the
# app uses (scoring.R) and saves the best performances to history.rds, which
# the app reads at startup. The current season is added live by the app.
#
# How to run: open this file in RStudio with the working directory set to your
# EvilFFB folder and click Source (or run source("build_history.R")).
# It downloads ~27 seasons of play-by-play, so expect it to take a while
# (roughly 10-30 minutes depending on your connection). Re-run it only if you
# change the scoring or after a season ends (bump LAST_SEASON).
# =============================================================================

library(tidyverse)
library(nflreadr)

source("scoring.R")

FIRST_SEASON <- 1999
LAST_SEASON  <- 2025   # last completed season; the app adds the current one live
KEEP         <- 100    # rows kept per board (the app shows the top 5)

keep_top <- function(df, n = KEEP) {
  df %>% arrange(desc(evil_pts)) %>% slice_head(n = n)
}

games <- list(); seasons_reg <- list(); seasons_all <- list()
quarters <- list(); plays <- list(); all_games <- list()

for (yr in FIRST_SEASON:LAST_SEASON) {
  message("Scoring ", yr, " ...")
  
  stats    <- load_player_stats(seasons = yr) %>% prep_stats()
  schedule <- load_schedule_season(yr)
  scored   <- score_games(stats, schedule)
  
  pbp  <- load_pbp_season(yr)
  pp   <- score_plays(pbp, stats, yr)
  rm(pbp); gc(verbose = FALSE)
  
  # Keep each season's best (regular season and playoffs both; the app filters)
  games[[as.character(yr)]] <- bind_rows(
    scored %>% filter(season_type == "REG") %>% keep_top(),
    scored %>% filter(season_type != "REG") %>% keep_top()
  ) %>%
    select(season, week, season_type, game_id, player_id, player_display_name,
           position, team, headshot_url, evil_pts)
  
  # Slim copy of every game, for career totals
  all_games[[as.character(yr)]] <- scored %>%
    select(season, week, season_type, player_id, player_display_name,
           position, team, headshot_url, evil_pts)
  
  seasons_reg[[as.character(yr)]] <- season_totals(scored, post = FALSE) %>% keep_top()
  seasons_all[[as.character(yr)]] <- season_totals(scored, post = TRUE)  %>% keep_top()
  
  quarters[[as.character(yr)]] <- bind_rows(
    pp$quarters %>% filter(season_type == "REG") %>% keep_top(),
    pp$quarters %>% filter(season_type != "REG") %>% keep_top()
  )
  plays[[as.character(yr)]] <- bind_rows(
    pp$plays %>% filter(season_type == "REG") %>% keep_top(),
    pp$plays %>% filter(season_type != "REG") %>% keep_top()
  )
}

# Overall boards: keep the top KEEP regular-season rows and top KEEP rows overall,
# so the app's "Include playoff games" switch works either way.
top_both <- function(lst) {
  df <- bind_rows(lst)
  bind_rows(df %>% filter(season_type == "REG") %>% keep_top(), keep_top(df)) %>%
    distinct()
}

history <- list(
  built_through = LAST_SEASON,
  games         = top_both(games),
  seasons_reg   = keep_top(bind_rows(seasons_reg)),
  seasons_all   = keep_top(bind_rows(seasons_all)),
  quarters      = top_both(quarters),
  plays         = top_both(plays),
  careers_reg   = career_totals(bind_rows(all_games), post = FALSE),
  careers_all   = career_totals(bind_rows(all_games), post = TRUE)
)

saveRDS(history, "history.rds")
message("Saved history.rds (", FIRST_SEASON, "-", LAST_SEASON, ").")
