# =============================================================================
# Build per-season data for the season dropdowns (run once, not part of the app)
#
# The Award Race, All-Evil Team and Player of the Week pages let people pick a
# past season. This script scores every season from 1999 through last season
# with the same formulas the app uses (scoring.R) and saves one small file per
# season to season_data/season_YYYY.rds. The app loads a season's file only
# when someone selects it. The current season is always computed live.
#
# It skips seasons that already have an up-to-date file, so re-running is cheap.
# Files made by an older version of this script (before the Teams page) are
# rebuilt automatically. After a season ends, bump LAST_SEASON and run it again
# to add that season. To redo everything (e.g. after changing scoring.R), set
# REBUILD <- TRUE.
#
# How to run: open this file in RStudio with the working directory set to the
# EFBLive folder and click Source (or source("build_seasons.R")). The first run
# downloads ~27 seasons of play-by-play, so expect 10-30+ minutes.
# =============================================================================

library(tidyverse)
library(nflreadr)

source("scoring.R")

FIRST_SEASON <- 1999
LAST_SEASON  <- 2025   # last completed season; the app adds the current one live
REBUILD      <- FALSE  # TRUE = rebuild seasons that already have a file
KEEP_PLAYS   <- 25     # plays / quarters kept per season and season type (the app shows the top 5)
TEAM_KEEP    <- 5      # ...plus each team's best 5, for the franchise records on the Teams page
FORMAT       <- 2      # bump when the file contents change; older files get rebuilt

dir.create("season_data", showWarnings = FALSE)

GAME_COLS <- c("season", "week", "season_type", "player_id", "player_display_name",
               "position", "team", "headshot_url", "evil_pts",
               # evil points by category, for the Teams page
               "pass_pts", "rush_pts", "rec_pts", "misc_pts", "st_pts")

for (yr in FIRST_SEASON:LAST_SEASON) {
  out <- file.path("season_data", sprintf("season_%d.rds", yr))
  if (file.exists(out) && !REBUILD && isTRUE(readRDS(out)$format >= FORMAT)) {
    message("Skipping ", yr, " (already built)")
    next
  }
  message("Scoring ", yr, " ...")
  
  stats    <- load_player_stats(seasons = yr) %>% prep_stats()
  schedule <- load_schedules(seasons = yr)
  scored   <- score_games(stats, schedule)
  
  pbp <- load_pbp_season(yr)
  pp  <- score_plays(pbp, stats, yr)
  dst <- score_dst(pbp, schedule)
  rm(pbp); gc(verbose = FALSE)
  
  # Plays and quarters only feed the top-5 boards, so keep the best per season
  # type, plus each team's best (franchise records). Moved teams are grouped
  # under one franchise so none of their plays get squeezed out.
  keep_best <- function(df) {
    fr <- c(STL = "LA", SD = "LAC", OAK = "LV")
    bind_rows(
      df %>% group_by(season_type) %>%
        slice_max(evil_pts, n = KEEP_PLAYS, with_ties = FALSE) %>% ungroup(),
      df %>% group_by(season_type, fr_team = coalesce(unname(fr[team]), team)) %>%
        slice_max(evil_pts, n = TEAM_KEEP, with_ties = FALSE) %>% ungroup() %>%
        select(-fr_team)
    ) %>% distinct()
  }
  
  saveRDS(list(
    format   = FORMAT,
    season   = yr,
    scored   = scored %>% select(all_of(GAME_COLS)),
    dst      = dst %>% select(any_of(c("season", "week", "season_type", "team", "opp",
                                       "player_id", "position", "evil_pts"))),
    plays    = keep_best(pp$plays),
    quarters = keep_best(pp$quarters),
    # a week is "done" once every regular-season game in it is final
    reg_weeks = schedule %>%
      filter(game_type == "REG") %>%
      group_by(week) %>%
      summarise(done = all(!is.na(result)), .groups = "drop")
  ), out, compress = "xz")
}

message("Done. Season files are in season_data/ (", FIRST_SEASON, "-", LAST_SEASON, ").")
