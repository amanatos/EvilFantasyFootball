# =============================================================================
# Add career totals to history.rds (quick: box scores only, no play-by-play)
#
# Run this once after build_history.R (it adds to the existing history.rds).
# build_history.R also does this itself, so after a full rebuild you don't
# need to run this file again.
#
# How to run: open in RStudio with the working directory set to your EvilFFB
# folder and click Source. Takes a minute or two.
# =============================================================================

library(tidyverse)
library(nflreadr)

source("scoring.R")

if (!file.exists("history.rds")) stop("history.rds not found. Run build_history.R first.")
history <- readRDS("history.rds")

FIRST_SEASON <- 1999
LAST_SEASON  <- history$built_through   # same seasons as the rest of the history

message("Loading box scores ", FIRST_SEASON, "-", LAST_SEASON, " ...")
stats    <- load_player_stats(seasons = FIRST_SEASON:LAST_SEASON) %>% prep_stats()
schedule <- load_schedules(seasons = FIRST_SEASON:LAST_SEASON)
scored   <- score_games(stats, schedule)

history$careers_reg <- career_totals(scored, post = FALSE)
history$careers_all <- career_totals(scored, post = TRUE)

saveRDS(history, "history.rds")
message("Added career totals for ", nrow(history$careers_reg), " players to history.rds.")
