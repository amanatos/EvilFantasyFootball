library(shiny)
library(tidyverse)
library(nflreadr)

SEASON <- 2026

source("scoring.R")   # POSITIONS, the scoring formula and play-by-play weights

# ---- Data ------------------------------------------------------------------
# The current season is downloaded live (box scores, schedule and the full
# play-by-play), which is the slowest part of starting the app. The scored
# results are saved to cache/live.rds and reused for LIVE_TTL_HOURS, so a
# restart within that window skips the downloads. If a download fails, the last
# saved copy is used instead. Delete the cache folder to force a fresh download.

LIVE_TTL_HOURS <- 6
CACHE_DIR      <- "cache"
LIVE_FILE      <- file.path(CACHE_DIR, "live.rds")
dir.create(CACHE_DIR, showWarnings = FALSE)

read_cache  <- function(f) if (file.exists(f)) tryCatch(readRDS(f), error = function(e) NULL)
# Write to a temp file first so a half-written cache is never read
write_cache <- function(x, f) {
  tmp <- paste0(f, ".tmp")
  ok <- tryCatch({ saveRDS(x, tmp); file.rename(tmp, f) }, error = function(e) FALSE)
  if (!isTRUE(ok)) unlink(tmp)
}

SCORING_HASH <- unname(tools::md5sum("scoring.R"))   # a scoring change invalidates the cache
live <- read_cache(LIVE_FILE)
live_ok <- identical(live$season, SEASON) && identical(live$scoring, SCORING_HASH)
live_age <- if (live_ok) difftime(Sys.time(), live$built, units = "hours") else Inf
if (!live_ok || live_age >= LIVE_TTL_HOURS) {
  fresh <- tryCatch({
    stats    <- load_player_stats(seasons = SEASON) %>% prep_stats()
    schedule <- load_schedule_season(SEASON)
    pbp      <- load_pbp_season(SEASON)
    list(season = SEASON, scoring = SCORING_HASH, built = Sys.time(),
         scored = score_games(stats, schedule), schedule = schedule,
         play_parts = score_plays(pbp, stats, SEASON),
         dst = score_dst(pbp, schedule),
         teams = load_teams(current = TRUE))
  }, error = function(e) {
    if (!identical(live$season, SEASON)) stop(e)
    warning("Live download failed, using the saved copy from ", format(live$built), ": ",
            conditionMessage(e))
    NULL
  })
  if (!is.null(fresh)) {
    live <- fresh
    write_cache(live, LIVE_FILE)
  }
  rm(fresh)
}

schedule <- live$schedule
scored   <- live$scored
# A copy saved before the app knew about PPR (only used when the download fails)
if (!"ppr_pts" %in% names(scored)) scored <- add_ppr(scored)

# A regular-season week counts as finished only when every game in it is final,
# so Player of the Week isn't crowned after the Thursday game.
reg_weeks <- schedule %>%
  filter(game_type == "REG") %>%
  group_by(week) %>%
  summarise(done = all(!is.na(result)), .groups = "drop")

latest_week <- max(scored$week, na.rm = TRUE)

# ---- Player of the Week ----------------------------------------------------
# Highest single-game score in each finished regular-season week.
# `b` is a season bundle (see CURRENT / load_season below).
potw_for <- function(b) {
  complete_weeks <- b$reg_weeks$week[b$reg_weeks$done]
  b$scored %>%
    filter(season_type == "REG", week %in% complete_weeks) %>%
    group_by(week) %>%
    slice_max(evil_pts, n = 1, with_ties = FALSE) %>%
    ungroup()
}

# A season bundle holds everything the Award Race, All-Evil Team and Player
# of the Week pages need for one season. The current season is live; past
# seasons are read from season_data/ (built once by build_seasons.R).
# plays, quarters and dst are filled in below, once they have been computed.
CURRENT <- list(season = SEASON, scored = scored, plays = NULL, quarters = NULL,
                dst = NULL, reg_weeks = reg_weeks)

potw <- potw_for(CURRENT)
current_potw <- potw %>% slice_max(week, n = 1, with_ties = FALSE)

# ---- Plays and quarters (play-by-play) --------------------------------------

play_parts     <- live$play_parts
play_scores    <- play_parts$plays
quarter_scores <- play_parts$quarters

# ---- Team Defense / Special Teams -------------------------------------------

TEAMS <- live$teams %>%
  transmute(team = team_abbr, team_name, team_nick, team_logo_espn,
            team_location = str_remove(team_name, paste0(" ", team_nick, "$")))

# Franchises that have moved since the early seasons keep their old city and
# the current team's logo, so past D/ST boards read correctly.
OLD_TEAMS <- TEAMS %>%
  filter(team %in% c("LA", "LAC", "LV")) %>%
  mutate(team          = unname(c(LA = "STL", LAC = "SD", LV = "OAK")[team]),
         team_location = unname(c(STL = "St. Louis", SD = "San Diego", OAK = "Oakland")[team]),
         team_name     = paste(team_location, team_nick))
TEAMS     <- bind_rows(TEAMS, filter(OLD_TEAMS, !team %in% TEAMS$team))
TEAM_LOC  <- setNames(TEAMS$team_location, TEAMS$team)
TEAM_NICK <- setNames(TEAMS$team_nick,     TEAMS$team)

# Attach team names and logos to D/ST rows (team abbreviation in `team`)
dress_dst <- function(df) {
  df %>%
    left_join(TEAMS, by = "team") %>%
    mutate(player_display_name = coalesce(team_name, team),
           headshot_url = team_logo_espn)
}
dst_scored <- dress_dst(live$dst)

CURRENT$plays    <- play_scores
CURRENT$quarters <- quarter_scores
CURRENT$dst      <- dst_scored

# Past seasons that have been built (season_data/season_YYYY.rds)
PAST_SEASONS <- list.files("season_data", pattern = "^season_[0-9]{4}[.]rds$") %>%
  sub("^season_([0-9]{4})[.]rds$", "\\1", .) %>% as.integer() %>%
  setdiff(SEASON) %>% sort(decreasing = TRUE)
SEASON_CHOICES <- c(setNames(SEASON, paste0(SEASON, " (current)")),
                    setNames(PAST_SEASONS, PAST_SEASONS))

# Load one season's bundle (past seasons are read once, then cached)
.season_cache <- new.env()
load_season <- function(yr) {
  yr <- as.integer(yr)
  if (yr == SEASON) return(CURRENT)
  key <- as.character(yr)
  if (is.null(.season_cache[[key]])) {
    b <- readRDS(file.path("season_data", sprintf("season_%d.rds", yr)))
    b$dst <- dress_dst(b$dst)
    # Files from before build_seasons.R saved PPR scores
    if (!"ppr_pts" %in% names(b$scored)) {
      b$scored <- mutate(b$scored, ppr_pts = NA_real_, passing_yards = NA_real_, chances = NA_real_)
    }
    .season_cache[[key]] <- b
  }
  .season_cache[[key]]
}

# ---- Saved results from past seasons ------------------------------------------
# Awards, Player of the Week winners and the other per-season summaries of past
# seasons never change, so they are computed once and saved to
# cache/derived.rds. The saved copy is thrown out automatically whenever
# app.R, scoring.R or any season_data file changes.
DERIVED_FILE <- file.path(CACHE_DIR, "derived.rds")
.fingerprint <- paste(tools::md5sum(c("app.R", "scoring.R",
                                      list.files("season_data", full.names = TRUE))),
                      collapse = "")
.derived <- read_cache(DERIVED_FILE)
if (!identical(.derived$fingerprint, .fingerprint)) .derived <- list(fingerprint = .fingerprint, parts = list())
.derived_dirty <- FALSE

# fn(season bundle) for every season, stacked. Past seasons come from the saved
# copy when there is one; the current season is always computed fresh.
per_season <- function(name, fn) {
  bind_rows(lapply(ACC_SEASONS, function(y) {
    if (y == SEASON) return(fn(load_season(y)))
    key <- paste(name, y)
    if (!key %in% names(.derived$parts)) {
      .derived$parts[key] <<- list(fn(load_season(y)))
      .derived_dirty <<- TRUE
    }
    .derived$parts[[key]]
  }))
}

# ---- History (1999 onward) ---------------------------------------------------
# Built once by build_history.R. The current season is added live on top, so a
# record-breaking performance this year shows up on the all-time boards.
HISTORY <- if (file.exists("history.rds")) readRDS("history.rds") else NULL

# ---- award_list helpers ---------------------------------------------------


fmt_pts   <- function(x) formatC(x, format = "f", digits = 2)   # always 2 decimals (52.50, not 52.5)
qtr_label <- function(q) if_else(q >= 5, "OT", paste0("Q", q))

# "Michael Penix Jr." -> c("Michael", "Penix Jr.")
split_name <- function(name) {
  parts <- strsplit(name, " ", fixed = TRUE)[[1]]
  if (length(parts) <= 1) return(c("", name))
  c(parts[1], paste(parts[-1], collapse = " "))
}

# ---- Player links, Hall of Fame badge and records ------------------------------
# A name with a player id links to that player's page (see the click handler in
# the page header). Without an id (D/ST units, league champions) it stays plain.
has_pid <- function(pid) length(pid) == 1 && !is.na(pid) && nzchar(pid)
pl_link <- function(pid, ...) {
  if (has_pid(pid)) tags$a(class = "pl-link", href = "#", `data-pid` = pid, ...) else tagList(...)
}
# Gold star badge for Hall of Famers (HOF_IDS is filled in by the Hall of Fame section)
hof_badge <- function(pid) {
  if (!has_pid(pid)) return(NULL)
  tagList(
    if (pid %in% HOF_IDS) span(class = "hof-badge", "\u2605 HOF"),
    # Red badge: a non-quarterback who has won Player of the Week
    if (pid %in% NONQB_IDS) span(class = "hof-badge club-badge", "NON-QB CLUB"),
    thanos_icons(pid),
    fr_logos(pid))
}
# Thanos icon for everyone in the Thanos Club, and the gauntlet for whoever's career is
# closest to equilibrium right now (both are filled in by the Thanos Club section)
thanos_icons <- function(pid) {
  if (!has_pid(pid)) return(NULL)
  tagList(
    if (pid %in% THANOS_IDS) {
      img(class = "fr-badge", src = "thanos_icon.png", alt = "Thanos Club", title = "Thanos Club")
    },
    if (pid %in% GAUNTLET_ID) {
      img(class = "fr-badge", src = "gauntlet_icon.png", alt = "Infinity Gauntlet",
          title = "Holds the gauntlet: closest career to equilibrium")
    })
}
# Team logo for each franchise whose all-time evil points leader this player is
# (FR_LEADERS is filled in by the Teams section)
fr_logos <- function(pid) {
  if (!has_pid(pid)) return(NULL)
  lapply(FR_LEADERS$franchise[FR_LEADERS$player_id == pid], function(fr) {
    nm <- TEAMS$team_name[match(fr, TEAMS$team)]
    img(class = "fr-badge", src = team_logo(fr), alt = fr,
        title = paste0(nm, " all-time evil points leader"))
  })
}
# TRUE where x ties the record value (ties count; NA-safe)
is_rec <- function(x, rec) !is.na(x) & is.finite(rec) & abs(x - rec) < 1e-6

top_games <- function(df, n = 5) {
  df %>% arrange(desc(evil_pts)) %>% slice_head(n = n)
}

top_totals <- function(df, n = 5, lowest = FALSE) {
  df %>%
    group_by(player_id, player_display_name, position) %>%
    summarise(team = last(team), headshot_url = last(headshot_url),
              games = n(), evil_pts = sum(evil_pts), .groups = "drop") %>%
    arrange(if (lowest) evil_pts else desc(evil_pts)) %>%
    slice_head(n = n)
}

# One award_list row: [rank] [score] [first / LAST / meta] [headshot]
#   pid    = player id: the name links to that player's page and Hall of Famers get a badge
#   record = TRUE paints the row gold (an all-time record)
lb_row <- function(rank, name, headshot, pts, meta,
                   first = NA, last = NA, logo = FALSE, whole = FALSE,
                   pid = NA_character_, record = FALSE) {
  nm <- if (!is.na(last)) c(coalesce(first, ""), last) else split_name(name)
  div(
    class = paste("lb-row", if (record) "is-record"),
    title = if (record) "All-time record",
    div(class = "lb-rank", rank),
    div(
      class = "lb-body",
      div(class = paste("lb-score", if (whole) "lb-score-whole"), if (whole) format(pts) else fmt_pts(pts)),
      div(class = "lb-name",
          pl_link(pid,
                  span(class = "lb-first", nm[1], hof_badge(pid)),
                  span(class = "lb-last",  nm[2])),
          span(class = "lb-meta",  meta)),
      if (!is.na(headshot) && nzchar(headshot)) {
        img(class = paste("lb-headshot", if (logo) "lb-logo"), src = headshot, alt = name,
            width = 94, height = 68,
            style = if (logo) "width:94px;height:68px;object-fit:contain;padding:6px;"
            else "width:94px;height:68px;object-fit:cover;object-position:center top;")
      } else {
        div(class = "lb-headshot lb-headshot-empty")
      }
    )
  )
}

# df needs columns: name, headshot, pts, meta (already sorted).
# Optional: first / last (name lines) and logo (TRUE for team logos).
leaderboard <- function(df, start_rank = 1, whole = FALSE) {
  if (!nrow(df)) return(div(class = "lb-empty", "Nothing evil yet."))
  opt <- function(col, i, default) if (col %in% names(df)) df[[col]][i] else default
  div(class = "lb", lapply(seq_len(nrow(df)), function(i) {
    lb_row(start_rank + i - 1, df$name[i], df$headshot[i], df$pts[i], df$meta[i],
           first = opt("first", i, NA), last = opt("last", i, NA),
           logo = isTRUE(opt("logo", i, FALSE)), whole = whole,
           pid = opt("pid", i, NA_character_), record = isTRUE(opt("record", i, FALSE)))
  }))
}

# year_class: lets a page's season dropdown update the script year on its cards
award_card <- function(title, subtitle, output_id, note = NULL, year_class = NULL) {
  div(
    class = "award-card",
    div(
      class = "award-head",
      div(class = "brand-lockup brand-sm",
          span(class = paste("brand-year", year_class), SEASON),
          span(class = "brand-text", "Evil Fantasy Football")),
      div(class = "award-name", title),
      div(class = "award-sub", subtitle)
    ),
    uiOutput(output_id),
    if (!is.null(note)) div(class = "award-note", note)
  )
}

headshot_img <- function(url, name, class, w, h) {
  if (length(url) && !is.na(url) && nzchar(url)) {
    img(class = class, src = url, alt = name, width = w, height = h,
        style = sprintf("width:%dpx;height:%dpx;object-fit:cover;object-position:center top;", w, h))
  } else {
    div(class = paste(class, "lb-headshot-empty"))
  }
}

# One Player of the Week row: [headshot] [first / LAST / meta] [WEEK nn]
potw_row <- function(wk, winners) {
  winner <- winners[winners$week == wk, ]
  week_box <- div(class = "potw-week",
                  span(class = "potw-week-label", "Week"),
                  span(class = "potw-week-num", sprintf("%02d", wk)))
  if (!nrow(winner)) {
    return(div(class = "potw-row potw-future",
               div(class = "potw-headshot"),
               div(class = "potw-body",
                   div(class = "lb-name",
                       span(class = "lb-first", "???????"),
                       span(class = "lb-last", "???????"))),
               week_box))
  }
  nm <- split_name(winner$player_display_name)
  pid <- winner$player_id
  rec <- is_rec(winner$evil_pts, REC$reg$game_max)   # best game ever: gold
  div(class = paste("potw-row", if (rec) "is-record"),
      title = if (rec) "All-time record: the most evil game ever",
      pl_link(pid, headshot_img(winner$headshot_url, winner$player_display_name, "potw-headshot", 80, 58)),
      div(class = "potw-body",
          div(class = "lb-name",
              pl_link(pid,
                      span(class = "lb-first", nm[1], hof_badge(pid)),
                      span(class = "lb-last", nm[2])),
              span(class = "lb-meta", paste0(winner$position, " \u00b7 ", winner$team,
                                             " \u00b7 ", fmt_pts(winner$evil_pts), " pts")))),
      week_box)
}

# Season dropdown shown at the top of the Award Race, All-Evil Team and
# Player of the Week pages. Hidden until at least one past season is built.
season_picker <- function(id) {
  if (!length(PAST_SEASONS)) return(NULL)
  div(class = "season-picker",
      tags$label(`for` = id, "Season"),
      selectInput(id, label = NULL, choices = SEASON_CHOICES, selected = SEASON,
                  selectize = FALSE, width = "auto"))
}

# The weekly winners for the chosen season (rendered by the server)
potw_grid <- function(b) {
  winners <- potw_for(b)
  n_weeks <- max(b$reg_weeks$week)
  half    <- ceiling(n_weeks / 2)
  div(class = "potw-grid",
      div(class = "potw-col", lapply(seq_len(half), potw_row, winners = winners)),
      div(class = "potw-col", lapply((half + 1):n_weeks, potw_row, winners = winners)))
}

potw_page <- function() {
  div(class = "potw-wrap",
      season_picker("season_potw"),
      div(class = "award-card potw-card",
          div(class = "award-head",
              div(class = "brand-lockup brand-sm",
                  span(class = "brand-year yr-potw", SEASON),
                  span(class = "brand-text", "Evil Fantasy Football")),
              div(class = "award-name potw-title", "Player of the Week")),
          uiOutput("potw_grid"),
          div(class = "award-note",
              "The award list you DON'T want to see your favorite player on.")))
}

# Small banner at the bottom of every page
potw_footer <- function() {
  body <- if (nrow(current_potw)) {
    w <- current_potw
    div(class = "potw-banner",
        headshot_img(w$headshot_url, w$player_display_name, "potw-banner-headshot", 74, 54),
        div(class = "potw-banner-text",
            span(class = "potw-banner-label",
                 paste0("Current Player of the Week \u00b7 Week ", w$week)),
            span(class = "potw-banner-name",
                 pl_link(w$player_id, w$player_display_name), hof_badge(w$player_id)),
            span(class = "lb-meta", paste0(w$position, " \u00b7 ", w$team, " \u00b7 ",
                                           fmt_pts(w$evil_pts), " evil pts"))))
  } else {
    div(class = "potw-banner",
        div(class = "potw-banner-text",
            span(class = "potw-banner-label", "Current Player of the Week"),
            span(class = "potw-banner-name", "To be crowned after Week 1")))
  }
  div(class = "site-footer", body)
}

# ---- How to Score & About content -----------------------------------------
# Edit the text and the scoring table freely. NOTE: this table is only what the
# page displays. The real math is the evil_pts formula (and PLAY_W) above, so
# if your league's scoring changes, update both.

SCORING <- tribble(
  ~category,       ~stat,                                         ~pts,
  "Passing",                      "Passing Yards (PY)",                          -0.04,
  "Passing",                      "Each Incomplete Pass (INC)",                  1,
  "Passing",                      "TD Pass (PTD)",                               -4,
  "Passing",                      "Interceptions Thrown (INT)",                  10,
  "Passing",                      "2pt Passing Conversion (2PC)",                -1,
  "Passing",                      "Sacked (SK)",                                 2,
  "Rushing",                      "Rushing Yards (RY)",                          -0.25,
  "Rushing",                      "Rushing Attempts (RA)",                       1,
  "Rushing",                      "TD Rush (RTD)",                               -2,
  "Rushing",                      "2pt Rushing Conversion (2PR)",                -1,
  "Receiving",                    "Receiving Yards (REY)",                       -0.05,
  "Receiving",                    "Each reception (REC)",                        -3,
  "Receiving",                    "TD Reception (RETD)",                         -2,
  "Receiving",                    "2pt Receiving Conversion (2PRE)",             -1,
  "Receiving",                    "Receiving Target (RET)",                      3,
  "Kicking",                      "Each PAT Missed (PATM)",                      5,
  "Kicking",                      "Total FG Missed (FGM)",                       1,
  "Kicking",                      "FG Missed (0-39 yards) (FGM0)",               10,
  "Kicking",                      "FG Missed (40-49 yards) (FGM40)",             10,
  "Kicking",                      "FG Missed (50-59 yards) (FGM50)",             5,
  "Kicking",                      "FG Missed (60+ yards) (FGM60)",               3,
  "Punting",                      "Blocked Punts (PTB)",                         25,
  "Miscellaneous",                "Kickoff Return TD (KRTD)",                    -6,
  "Miscellaneous",                "Punt Return TD (PRTD)",                       -6,
  "Miscellaneous",                "Fumble Recovered for TD (FTD)",               -6,
  "Miscellaneous",                "Total Fumbles (FUM)",                         5,
  "Miscellaneous",                "Total Fumbles Lost (FUML)",                   10,
  "Miscellaneous",                "Team Loss (TL)",                              1,
  "Miscellaneous",                "Interception Return TD (INTTD)",              -6,
  "Miscellaneous",                "Fumble Return TD (FRTD)",                     -6,
  "Miscellaneous",                "Blocked Punt or FG return for TD (BLKKRTD)",  -6,
  "Miscellaneous",                "2pt Return (2PTRET)",                         -2,
  "Miscellaneous",                "1pt Safety (1PSF)",                           1000,
  "Team Defense / Special Teams", "Kickoff Return TD (KRTD)",                    -6,
  "Team Defense / Special Teams", "Punt Return TD (PRTD)",                       -6,
  "Team Defense / Special Teams", "Interception Return TD (INTTD)",              -6,
  "Team Defense / Special Teams", "Fumble Return TD (FRTD)",                     -6,
  "Team Defense / Special Teams", "Blocked Punt or FG return for TD (BLKKRTD)",  -6,
  "Team Defense / Special Teams", "2pt Return (2PTRET)",                         -2,
  "Team Defense / Special Teams", "1pt Safety (1PSF)",                           1000,
  "Team Defense / Special Teams", "Each Sack (SK)",                              -1,
  "Team Defense / Special Teams", "Blocked Punt, PAT or FG (BLKK)",              -2,
  "Team Defense / Special Teams", "Each Interception (INT)",                     -2,
  "Team Defense / Special Teams", "Each Fumble Recovered (FR)",                  -2,
  "Team Defense / Special Teams", "Each Safety (SF)",                            -2,
  "Team Defense / Special Teams", "Points Allowed (PA)",                         0.25,
  "Team Defense / Special Teams", "0 points allowed (PA0)",                      -5,
  "Team Defense / Special Teams", "1-6 points allowed (PA1)",                    -4,
  "Team Defense / Special Teams", "7-13 points allowed (PA7)",                   -3,
  "Team Defense / Special Teams", "14-17 points allowed (PA14)",                 -1,
  "Team Defense / Special Teams", "28-34 points allowed (PA28)",                 1,
  "Team Defense / Special Teams", "35-45 points allowed (PA35)",                 3,
  "Team Defense / Special Teams", "46+ points allowed (PA46)",                   5,
  "Team Defense / Special Teams", "Less than 100 total yards allowed (YA100)",   -5,
  "Team Defense / Special Teams", "100-199 total yards allowed (YA199)",         -3,
  "Team Defense / Special Teams", "200-299 total yards allowed (YA299)",         -2,
  "Team Defense / Special Teams", "350-399 total yards allowed (YA399)",         1,
  "Team Defense / Special Teams", "400-449 total yards allowed (YA449)",         3,
  "Team Defense / Special Teams", "450-499 total yards allowed (YA499)",         5,
  "Team Defense / Special Teams", "500-549 total yards allowed (YA549)",         6,
  "Team Defense / Special Teams", "550+ total yards allowed (YA550)",            7
)

scoring_card <- function(cat) {
  rows <- SCORING[SCORING$category == cat, ]
  div(class = "score-card",
      div(class = "score-cat", cat),
      lapply(seq_len(nrow(rows)), function(i) {
        pts <- rows$pts[i]
        div(class = "score-row",
            span(class = "score-stat", rows$stat[i]),
            span(class = paste("score-pts", if (pts < 0) "score-good" else "score-evil"),
                 sub("^-", "\u2212", format(pts, drop0trailing = TRUE))))
      }))
}

how_to_score_page <- function() {
  div(class = "text-wrap",
      div(class = "award-card text-card",
          div(class = "award-head",
              div(class = "brand-lockup brand-sm",
                  span(class = "brand-year", SEASON),
                  span(class = "brand-text", "Evil Fantasy Football")),
              div(class = "award-name potw-title", "How to Score")),
          div(class = "prose",
              p("In Evil Fantasy Football, instead of rooting for yards and touchdowns, you want the opposite. Interceptions, incompletions, 
                sacks, drops, fumbles, or anything negative that a player can do. Even something as simple as losing the game."),
              p("Scores come from each player's weekly box score. A player also gets a one point bonus ",
                "whenever their team loses. If your player ever contributes to the illustrious one-point safety, they get 1000 points. Red numbers ",
                "add evil points; grey numbers take them away. Yardage is scored per yard, so ",
                "a 300-yard passing day is worth \u221212."),
              p("Each Team Defense / Special Teams unit is scored too, and one D/ST earns a spot on each All-Evil Team. ",
                "The awards and history boards track individual players (QB, RB, WR, TE, K and P)."),
              p(class = "prose-kicker", "Please Draft Responsibly")),
          div(class = "score-grid", lapply(unique(SCORING$category), scoring_card))))
}

# ---- The Prophecy (clickable scroll on the About page) ----
# One string per line; "" starts a new stanza.
PROPHECY <- c(
  "Somewhere in a land far far away",
  "Andsometimes.y was packing in Green Bay",
  "Preparing for fantasy football draft he had that day",
  "When suddenly he thought of a new way to play",
  "",
  "The fantasy football world began to shake",
  "Players got points for making mistakes",
  "Delicious turnovers out of the oven, freshly baked",
  "Meatball subs from a guy named Drake",
  "",
  "Twenty brave soldiers began on their quest",
  "To assemble the worst team, not the best",
  "And for those who are evil enough to pass the test",
  "Only one will stand above the rest"
)

prophecy_scroll <- function() {
  stanzas <- split(PROPHECY[PROPHECY != ""], cumsum(PROPHECY == "")[PROPHECY != ""])
  div(
    class = "prophecy",
    div(
      class = "scroll", role = "button", tabindex = "0", `aria-expanded` = "false",
      `aria-label` = "Open the prophecy scroll",
      onclick = "this.classList.toggle('open'); this.setAttribute('aria-expanded', this.classList.contains('open'));",
      onkeydown = "if (event.key === 'Enter' || event.key === ' ') { event.preventDefault(); this.click(); }",
      img(class = "scroll-roller scroll-roller-top", src = "scroll_top.png", alt = ""),
      div(class = "scroll-paper",
          div(class = "scroll-text",
              div(class = "scroll-title", "The Prophecy"),
              lapply(stanzas, function(lines) {
                p(class = "scroll-stanza", lapply(seq_along(lines), function(i) {
                  tagList(lines[i], if (i < length(lines)) br())
                }))
              }))),
      img(class = "scroll-roller scroll-roller-bottom", src = "scroll_bottom.png", alt = ""),
      div(class = "scroll-seal", "E")
    ),
    div(class = "scroll-hint",
        span(class = "hint-closed", "Click the scroll to reveal the prophecy"),
        span(class = "hint-open", "Click to roll it back up"))
  )
}

# Intro text at the top of the History page
history_intro <- function() {
  div(class = "text-wrap history-intro",
      div(class = "prose",
          # ---- Filler text: replace with your own ----
          p("Although this league was made in 2026, players have been playing Evil Fantasy ",
            "Football without even knowing it. These boards go back to 1999 and score every game, ",
            "season, quarter and play. Here, we see if any of this year's ",
            "players stack up against the all-time villains.")))
}

# Social media links shown at the bottom of the About page
SOCIALS <- list(
  list(label = "YouTube",   icon = "youtube",   url = "https://www.youtube.com/@AndSometimesYlytics"),
  list(label = "Instagram", icon = "instagram", url = "https://www.instagram.com/andsometimes.y/"),
  list(label = "TikTok",    icon = "tiktok",    url = "https://www.tiktok.com/@andsometimes.y"),
  list(label = "X",         icon = "x-twitter", url = "https://x.com/ands0metimesy"),
  list(label = "Bluesky",   icon = "bluesky",   url = "https://bsky.app/profile/andsometimes-y.bsky.social")
)

social_links <- function() {
  div(class = "socials",
      div(class = "socials-label", "Follow along"),
      div(class = "socials-row",
          lapply(SOCIALS, function(s) {
            tags$a(class = "social-btn", href = s$url, target = "_blank",
                   rel = "noopener noreferrer", title = s$label,
                   icon(s$icon), span(s$label))
          })))
}

about_page <- function() {
  div(class = "text-wrap",
      div(class = "award-card text-card",
          div(class = "award-head",
              div(class = "brand-lockup brand-sm",
                  span(class = "brand-year", SEASON),
                  span(class = "brand-text", "Evil Fantasy Football")),
              div(class = "award-name potw-title", "About")),
          div(class = "prose",
              # ---- Filler text: replace with your own ----
              p("Evil Fantasy Football was inspired by leagues that reward kickers for missing field goals. ",
                "What if that idea was applied to every single position? Quarterbacks throwing picks. ",
                "A crucial drop or fumble. Defenses that get rewarded for ALLOWING ",
                "points. In Evil Fantasy Football, you want to draft the worst team possibe."),
              p("But the players have to play. Turnovers, sacks, drops ",
                "and missed kicks light up the scoreboard, but touchdowns and big gains are penalized. Only ",
                "so many have what it takes to build such a diabolical roster. May the worst team win!")),
          prophecy_scroll(),
          div(class = "prose",
              h4(class = "prose-head", "The Awards"),
              tags$ul(
                tags$li(tags$b("Rex Grossman Performance of the Year"), " \u2013 the most evil single game of the season."),
                tags$li(tags$b("Jon Kitna Most Villainous Player"), " \u2013 the most evil points over the whole season."),
                tags$li(tags$b("Jalen Hurts Play of the Year"), " \u2013 the most evil single play."),
                tags$li(tags$b("Carson Palmer Hot Hand Award"), " \u2013 the most evil single quarter."),
                tags$li(tags$b("Goody Two-Shoes"), " \u2013 the player with the fewest evil points all season."),
                tags$li(tags$b("Thanos's Strongest Soldier Award"), " \u2013 the player whose evil points and ESPN PPR points are closest to equal over the season."),
                tags$li(tags$b("Player of the Week"), " \u2013 the week's most evil single-game score.")
              ),
              p(class = "prose-kicker", "May the worst team win.")),
          social_links()))
}

# ---- UI --------------------------------------------------------------------

# ---- All-Evil Team ------------------------------------------------------------
# First and Second Team: 1 QB, 1 RB, 2 WR, 1 TE, 1 flex (the best remaining
# RB/WR/TE), plus 1 K, 1 P and 1 D/ST. Players are ranked by season total evil
# points; the Second Team is picked from whoever the First Team left over.

build_all_evil <- function(scored_df, dst_df) {
  players <- top_totals(scored_df, n = nrow(scored_df))   # sorted, most evil first
  defense <- top_totals(dst_df,    n = nrow(dst_df))
  used <- character()
  
  # Best `n` players at `pos` who aren't already on a team (NULL slots if there aren't enough)
  take <- function(pool, pos, n = 1) {
    r <- pool %>% filter(position %in% pos, !player_id %in% used) %>% slice_head(n = n)
    used <<- c(used, r$player_id)
    lapply(seq_len(n), function(i) if (i <= nrow(r)) r[i, ] else NULL)
  }
  
  make_team <- function() {
    qb <- take(players, "QB")[[1]]; rb <- take(players, "RB")[[1]]
    wr <- take(players, "WR", 2);   te <- take(players, "TE")[[1]]
    list(QB = qb, RB = rb, WR1 = wr[[1]], WR2 = wr[[2]], TE = te,
         FLEX = take(players, c("RB", "WR", "TE"))[[1]],   # picked after the starters
         K = take(players, "K")[[1]], P = take(players, "P")[[1]],
         DST = take(defense, "DST")[[1]])
  }
  first <- make_team()
  list(first = first, second = make_team())
}

# One player in the formation. `slot` is the lineup spot; col/row place it on the grid.
evil_tile <- function(r, label, col = NULL, row = NULL) {
  pos <- if (!is.null(col)) sprintf("grid-column:%d;grid-row:%d;", col, row) else ""
  if (is.null(r)) {
    return(div(class = "ae-tile ae-vacant", style = pos,
               div(class = "ae-pos", label), div(class = "ae-blank"),
               div(class = "ae-meta", "\u2014")))
  }
  if (identical(r$position, "DST")) {
    pic <- img(class = "ae-headshot ae-logo", src = r$headshot_url, alt = r$player_display_name,
               style = "width:92px;height:66px;object-fit:contain;")
    nm  <- c(TEAM_LOC[[r$team]], paste(coalesce(TEAM_NICK[[r$team]], r$team), "D/ST"))
    meta <- fmt_pts(r$evil_pts)
  } else {
    pic  <- headshot_img(r$headshot_url, r$player_display_name, "ae-headshot", 92, 66)
    nm   <- split_name(r$player_display_name)
    meta <- paste0(r$team, " \u00b7 ", fmt_pts(r$evil_pts))
  }
  pid <- if (identical(r$position, "DST")) NA_character_ else r$player_id
  div(class = "ae-tile", style = pos,
      div(class = "ae-pos", label),
      pl_link(pid, pic),
      div(class = "ae-name",
          pl_link(pid, span(class = "ae-first", nm[1], hof_badge(pid)), span(class = "ae-last", nm[2]))),
      div(class = "ae-meta", meta))
}

# Season + First/Second Team dropdowns at the top of the All-Evil Team page
all_evil_pickers <- function() {
  div(class = "season-picker ae-pickers",
      if (length(PAST_SEASONS)) tagList(
        tags$label(`for` = "season_allevil", "Season"),
        selectInput("season_allevil", label = NULL, choices = SEASON_CHOICES,
                    selected = SEASON, selectize = FALSE, width = "auto")),
      tags$label(`for` = "allevil_team", "Team"),
      selectInput("allevil_team", label = NULL,
                  choices = c("First Team" = "first", "Second Team" = "second"),
                  selectize = FALSE, width = "auto"))
}

# One team, lined up like a football team: offense on the field, K / P / D/ST below.
all_evil_card <- function(title, t, season) {
  tile <- function(slot, label = slot, ...) evil_tile(t[[slot]], label, ...)
  flex_label <- if (is.null(t$FLEX)) "FLEX" else paste("FLEX \u00b7", t$FLEX$position)
  ol <- lapply(seq_len(5), function(i) {
    div(class = "ae-tile ae-ol", style = sprintf("grid-column:%d;grid-row:1;", i + 1),
        div(class = "ae-pos", "OL"),
        div(class = "ae-headshot lb-headshot-empty"),
        div(class = "ae-name", span(class = "ae-first", "Use Your"), span(class = "ae-last", "Imagination")),
        div(class = "ae-meta", "\u2014"))
  })
  div(class = "award-card ae-card",
      div(class = "award-head",
          div(class = "brand-lockup brand-sm",
              span(class = "brand-year", season),
              span(class = "brand-text", "Evil Fantasy Football")),
          div(class = "award-name potw-title", title)),
      div(class = "ae-scroll",
          div(class = "ae-formation",
              tile("WR1", "WR", 1, 1), ol, tile("TE", "TE", 7, 1), tile("WR2", "WR", 9, 1),
              tile("QB", "QB", 4, 2), tile("FLEX", flex_label, 8, 2),
              tile("RB", "RB", 4, 3))),
      div(class = "ae-spec-label", "Special Teams & Defense"),
      div(class = "ae-scroll",
          div(class = "ae-spec", tile("K", "K"), tile("P", "P"), tile("DST", "D/ST"))))
}

# ---- Equilibrium: evil points vs. ESPN PPR points --------------------------------
# A Thanos Game or Thanos Season is one where a player's evil and PPR points are
# exactly equal (0-0 doesn't count). Thanos's Strongest Soldier Award ("equilibrium" in
# the code) goes to whoever comes closest over a season. Points are added up in whole
# hundredths, so a tie is exact.

# Season minimums, so small samples don't count: games and PPR points, plus passing
# yards (QB) or carries + targets (RB, WR, TE). They grow week by week during a season.
EQ_MIN <- c(games = 8, ppr = 50, QB = 1500, RB = 100, WR = 50, TE = 50)
EQ_CAREER_GAMES <- 50      # career minimum (regular season games)

# One row per player for one season: evil, PPR and the gap (evil minus PPR), closest first
season_balance <- function(b, post = FALSE) {
  share <- mean(b$reg_weeks$done)   # how much of the season has been played
  b$scored %>%
    filter(post | season_type == "REG", !is.na(evil_pts), !is.na(ppr_pts)) %>%
    arrange(week) %>%
    group_by(player_id) %>%
    summarise(season = b$season, player_display_name = last(player_display_name),
              position = last(position), team = last(team), headshot_url = last(headshot_url),
              games = n(), pass_yds = sum(passing_yards), chances = sum(chances),
              evil = sum(round(100 * evil_pts)), ppr = sum(round(100 * ppr_pts)), .groups = "drop") %>%
    mutate(gap = (evil - ppr) / 100, evil = evil / 100, ppr = ppr / 100,
           no_targets = position %in% c("RB", "WR", "TE") & b$season %in% NO_TARGET_SEASONS,
           enough = games >= EQ_MIN[["games"]] * share & ppr >= EQ_MIN[["ppr"]] * share &
             case_when(position == "QB" ~ pass_yds >= EQ_MIN[["QB"]] * share,
                       position %in% c("RB", "WR", "TE") ~
                         chances >= unname(EQ_MIN[position]) * share,
                       TRUE ~ TRUE),
           eligible = enough & !no_targets & !(evil == 0 & ppr == 0)) %>%
    arrange(abs(gap), desc(ppr))
}

# The Strongest Soldier race. evil_pts holds the size of the gap, which is what the
# award is decided on.
equilibrium_race <- function(b, post = FALSE) {
  season_balance(b, post) %>%
    filter(eligible) %>%
    mutate(evil_pts = abs(gap))
}

# ---- Accolades: who has won each award the most ---------------------------------
# Every season (the current one as it stands) is scored for the Award Race winners,
# the weekly Player of the Week winners and the All-Evil selections. Players are
# then ranked by how many they have; ties go to the evil points from the games or
# seasons they won them in (for Goody Two-Shoes the lowest total wins the tie, and
# for Thanos's Strongest Soldier the smallest total gap).

season_accolades <- function(b, post) {
  rg   <- function(df) if (post) df else filter(df, season_type == "REG")
  keep <- function(df, award) {
    df %>% transmute(award = award, season = b$season,
                     tier = if ("tier" %in% names(df)) tier else NA_character_,
                     player_id, player_display_name, position, team, headshot_url, evil_pts)
  }
  one <- function(df, award) keep(slice_head(df, n = 1), award)
  sc  <- rg(b$scored)
  
  team <- build_all_evil(sc, rg(b$dst))
  picks <- bind_rows(lapply(c("first", "second"), function(tier) {
    bind_rows(lapply(team[[tier]], function(r) if (!is.null(r)) mutate(r, tier = tier)))
  }))
  
  bind_rows(
    keep(potw_for(b), "potw"),
    one(arrange(sc, desc(evil_pts)),                   "performance"),
    one(top_totals(sc, n = 1),                          "villainous"),
    one(arrange(rg(b$plays), desc(evil_pts)),           "play"),
    one(arrange(rg(b$quarters), desc(evil_pts)),        "hot_hand"),
    one(top_totals(sc, n = 1, lowest = TRUE),           "goody"),
    one(equilibrium_race(b, post),                      "equilibrium"),
    keep(filter(picks, position != "DST"), "all_evil"),
    keep(filter(picks, position == "DST"), "all_evil_dst")
  )
}

# Computed once at startup, with and without playoff games
ACC_SEASONS <- sort(c(PAST_SEASONS, SEASON))
ACCOLADES <- lapply(c(reg = FALSE, post = TRUE), function(post) {
  per_season(paste0("accolades_", post), function(b) season_accolades(b, post))
})
# Every season's Player of the Week winners (regular season, finished weeks)
ALL_POTW <- per_season("potw", potw_for)

# Top 5 players by number of wins of one award, as award_list rows
accolade_board <- function(acc, key, lowest = FALSE) {
  span_txt <- function(a, b) if_else(a == b, as.character(a), paste0(a, "\u2013", b))
  # A franchise that moved keeps one D/ST record (STL -> LA, SD -> LAC, OAK -> LV)
  moved <- c(STL = "LA", SD = "LAC", OAK = "LV")
  acc %>%
    filter(award == key) %>%
    mutate(team      = if_else(position == "DST", coalesce(unname(moved[team]), team), team),
           player_id = if_else(position == "DST", team, player_id)) %>%
    arrange(season) %>%
    group_by(player_id) %>%
    summarise(player_display_name = last(player_display_name), position = last(position),
              team = last(team), headshot_url = last(headshot_url[!is.na(headshot_url)]),
              wins = n(), pts = sum(evil_pts),
              firsts = sum(tier %in% "first"), seconds = sum(tier %in% "second"),
              first_season = min(season), last_season = max(season), .groups = "drop") %>%
    arrange(desc(wins), if (lowest) pts else desc(pts)) %>%
    slice_head(n = 5) %>%
    mutate(is_dst = position == "DST") %>%
    transmute(
      name = player_display_name, headshot = headshot_url, pts = wins,
      pid = if_else(is_dst, NA_character_, player_id),
      record = wins == max(wins) & wins > 1,   # most wins of the award (more than one): gold
      first = if_else(is_dst, unname(TEAM_LOC[team]), NA_character_),
      last  = if_else(is_dst, paste(coalesce(unname(TEAM_NICK[team]), team), "D/ST"), NA_character_),
      logo  = is_dst,
      meta  = if (key %in% c("all_evil", "all_evil_dst")) {
        paste0(if_else(is_dst, "D/ST", position), " \u00b7 ", firsts, "\u00d7 1st \u00b7 ",
               seconds, "\u00d7 2nd \u00b7 ", span_txt(first_season, last_season))
      } else {
        paste0(position, " \u00b7 ", span_txt(first_season, last_season))
      })
}

# ---- Playoff games and the Non-QB Club -------------------------------------------
# Every playoff game, tagged with its round. Each season has up to four playoff
# weeks, in order: Wild Card, Divisional, Conference Championship, Super Bowl.
PLAYOFF_GAMES <- per_season("playoffs", function(b) {
  s <- b$scored %>% filter(season_type == "POST")
  if (!nrow(s)) return(NULL)
  wk <- sort(unique(s$week))
  mutate(s, round = c("Wild Card", "Divisional", "Conference Championship", "Super Bowl")[match(week, wk)])
})

# Non-quarterbacks who have won Player of the Week (regular season, finished weeks)
NONQB_WINS <- ALL_POTW %>%
  filter(position != "QB") %>% arrange(season, week)
NONQB_IDS <- unique(NONQB_WINS$player_id)

# ---- The Thanos Club --------------------------------------------------------------
# Every quarterback with a Thanos Game (playoffs included), everyone with a Thanos
# Season (regular season, finished seasons only), and the closest career.
THANOS_QB <- per_season("thanos_qb", function(b) {
  b$scored %>%
    filter(position == "QB", round(100 * evil_pts) == round(100 * ppr_pts),
           round(100 * ppr_pts) != 0) %>%
    select(season, week, season_type, player_id, player_display_name, position, team,
           headshot_url, evil_pts)
}) %>% arrange(season, week)

BALANCE <- per_season("balance", season_balance)

THANOS_SEASONS <- BALANCE %>%
  filter(eligible, gap == 0, season != SEASON | all(CURRENT$reg_weeks$done)) %>%
  arrange(season)

# Careers since 1999. RBs, WRs and TEs who played in a season without targets are
# left out, because their career evil total is wrong.
CLOSEST_CAREER <- BALANCE %>%
  arrange(season) %>%
  group_by(player_id) %>%
  summarise(player_display_name = last(player_display_name), position = last(position),
            team = last(team), headshot_url = last(headshot_url[!is.na(headshot_url)]),
            first_season = min(season), last_season = max(season), games = sum(games),
            evil = sum(round(100 * evil)), ppr = sum(round(100 * ppr)),
            no_targets = any(season %in% NO_TARGET_SEASONS), .groups = "drop") %>%
  filter(games >= EQ_CAREER_GAMES, !(position %in% c("RB", "WR", "TE") & no_targets)) %>%
  mutate(gap = (evil - ppr) / 100, evil = evil / 100, ppr = ppr / 100) %>%
  arrange(abs(gap), desc(ppr)) %>%
  slice_head(n = 1)

# FALSE until build_seasons.R has added PPR scores to every past season
THANOS_READY <- all(PAST_SEASONS %in% BALANCE$season)

# Everyone in the club: they get the Thanos icon next to their name
THANOS_IDS <- if (THANOS_READY) unique(c(THANOS_SEASONS$player_id, THANOS_QB$player_id)) else character()
# Whoever holds the gauntlet: it moves by itself when someone else gets closer
GAUNTLET_ID <- if (THANOS_READY) CLOSEST_CAREER$player_id else character()

# ---- Hall of Fame ---------------------------------------------------------------
# Ways in:
#   1. By the numbers: retired, and an All-Evil score at or above the bar.
#      Score = 2 per First Team + 1 per Second Team + HOF_MVP_PTS per Most
#      Villainous Player award. Quarterbacks need HOF_BAR_QB (the MVP always
#      goes to a QB); everyone else, kickers and punters included, needs HOF_BAR_OTHER.
#   2. Fan vote: each year, fans pick one of 10 retired finalists. Add the winner
#      to HOF_FAN_VOTE below.
#   3. League champions: add the winners of your two leagues to HOF_LEAGUE_WINNERS.
# "Retired" = hasn't played in the last HOF_YEARS_OUT seasons (the current season
# counts, so with 2 a player is retired once he has missed this season and last).

HOF_MVP_PTS    <- 5
HOF_BAR_QB     <- 8
HOF_BAR_OTHER  <- 5
HOF_YEARS_OUT  <- 2

# Set to TRUE to show the fan vote Finalists card on the Hall of Fame page
HOF_SHOW_FINALISTS <- FALSE

# The Hall only counts finished seasons: the current one is left out until every
# regular-season game is final.
HOF_LAST_SEASON <- if (all(CURRENT$reg_weeks$done)) SEASON else SEASON - 1

# Fan vote winners, one per year. Spell the name exactly as it appears on the site, e.g.
#   HOF_FAN_VOTE <- tibble(year = c(2027, 2028), player = c("Jon Kitna", "Brett Favre"))
HOF_FAN_VOTE <- tibble(year = integer(), player = character())

# League champions from your two leagues, e.g.
#   HOF_LEAGUE_WINNERS <- tibble(season = 2026, league = "League 1", winner = "Nick")
HOF_LEAGUE_WINNERS <- tibble(season = integer(), league = character(), winner = character())

# Blurb at the top of the page. Edit the wording however you like.
# The blurb at the top of the Non-QB Club card. Edit the text freely.
nonqb_blurb <- function() {
  div(class = "prose",
      p("Quarterbacks have won almost every single Evil Fantasy Football Player of the Week. These ",
        nrow(NONQB_WINS), " players are the only listed non-QBs ever to claim the award."))
}

# The blurb at the top of the Thanos Club card. Edit the text freely.
thanos_blurb <- function() {
  div(class = "prose",
      p("Perfectly balanced, as all things should be. A ", tags$b("Thanos Game"), " is when a player's evil ",
        "points and ESPN PPR points are exactly the same. Quarterbacks almost never do it, and ",
        "doing it over a whole season is rarer still."))
}

# The Thanos Club card: Thanos Seasons, quarterback Thanos Games and the closest career
thanos_club <- function() {
  if (!THANOS_READY) {
    return(div(class = "lb-empty", "Run build_seasons.R once to add PPR scores to past seasons."))
  }
  season_tiles <- lapply(seq_len(nrow(THANOS_SEASONS)), function(i) {
    r <- THANOS_SEASONS[i, ]
    hof_tile(r$player_display_name, r$headshot_url, "THANOS SEASON",
             paste0(r$position, " \u00b7 ", r$team),
             paste0(r$season, " \u00b7 ", fmt_pts(r$evil), " pts"),
             pid = r$player_id, purple = TRUE)
  })
  qb_tiles <- lapply(seq_len(nrow(THANOS_QB)), function(i) {
    r <- THANOS_QB[i, ]
    hof_tile(r$player_display_name, r$headshot_url, "THANOS GAME",
             paste0(r$position, " \u00b7 ", r$team),
             paste0(r$season, " Week ", r$week, " \u00b7 ", fmt_pts(r$evil_pts)),
             pid = r$player_id)
  })
  div(
    class = "thanos-club",
    thanos_blurb(),
    div(class = "hof-group", "Thanos Seasons"),
    hof_grid(season_tiles, "No one has had a Thanos Season yet."),
    div(class = "hof-group", "Quarterback Thanos Games"),
    hof_grid(qb_tiles, "No quarterback has had a Thanos Game yet."),
    div(class = "hof-group", "Closest Career to Equilibrium"),
    closest_career(),
    div(class = "award-note",
        paste0("Since 1999. Thanos Seasons need at least ", EQ_MIN[["games"]], " games, ", EQ_MIN[["ppr"]],
               " PPR points and a regular workload. ",
               "Careers need ", EQ_CAREER_GAMES, " regular season games. Running backs, receivers and tight ends ",
               "are left out of ", min(NO_TARGET_SEASONS), "\u2013", max(NO_TARGET_SEASONS),
               ", when targets weren't recorded, and so are their careers if they played in those years.")))
}

# The player whose career evil and PPR totals are closest
closest_career <- function() {
  r <- CLOSEST_CAREER
  if (!nrow(r)) return(div(class = "lb-empty", "Nobody has played enough games yet."))
  nm <- split_name(r$player_display_name)
  div(class = "eq-career",
      div(class = "pl-head",
          pl_link(r$player_id, headshot_img(r$headshot_url, r$player_display_name, "pl-headshot", 150, 110)),
          div(class = "pl-id",
              div(class = "lb-name pl-name",
                  pl_link(r$player_id,
                          span(class = "lb-first", nm[1], hof_badge(r$player_id)),
                          span(class = "lb-last", nm[2]))),
              div(class = "pl-sub", paste0(r$position, " \u00b7 ", r$team, " \u00b7 ",
                                           hof_span(r$first_season, r$last_season), " \u00b7 ",
                                           r$games, " games")))),
      div(class = "pl-stats",
          stat_box("Evil pts", fmt_pts(r$evil)),
          stat_box("Apart", fmt_pts(abs(r$gap))),
          stat_box("PPR pts", fmt_pts(r$ppr))))
}

hof_blurb <- function() {
  div(class = "prose",
      p("The Hall of Fame cements the Evil Fantasy Football legends forever. Once a player ",
        "retires, there are three ways through the gates."),
      tags$ul(
        tags$li(tags$b("By the numbers"), " \u2013 each First Team All-Evil selection is worth 2 points, ",
                "each Second Team selection 1, and each Most Villainous Player award ", HOF_MVP_PTS, ". ",
                "Quarterbacks need ", HOF_BAR_QB, " points to get in. Every other position ",
                "needs ", HOF_BAR_OTHER, "."),
        tags$li(tags$b("Fan vote"), " \u2013 every year, fans vote for a new member from 10 retired finalists."),
        tags$li(tags$b("League champions"), " \u2013 the winners of the Andsometimes.y Evil Fantasy Football leagues ",
                "share the Hall with football's most infamous villains")),
      p("Players who would make the Hall if they retired today are listed below the Inductees as ",
        tags$b("On Track"), "."))
}

# One row per player: last/first season played and name, position and headshot
PLAYER_INDEX <- per_season("index", function(b) {
  b$scored %>%
    distinct(player_id, player_display_name, position, team, headshot_url) %>%
    mutate(season = b$season)
}) %>%
  arrange(season) %>%
  group_by(player_id) %>%
  summarise(player_display_name = last(player_display_name), position = last(position),
            team = last(team), headshot_url = last(headshot_url[!is.na(headshot_url)]),
            first_played = min(season), last_played = max(season), .groups = "drop")

# Everyone with an All-Evil selection, scored against the bars
HOF_CANDIDATES <- local({
  acc <- ACCOLADES$reg %>% filter(season <= HOF_LAST_SEASON)
  acc %>%
    filter(award == "all_evil") %>%
    group_by(player_id) %>%
    summarise(first_team = sum(tier %in% "first"), second_team = sum(tier %in% "second"),
              .groups = "drop") %>%
    left_join(acc %>% filter(award == "villainous") %>% count(player_id, name = "mvps"),
              by = "player_id") %>%
    mutate(mvps = replace_na(mvps, 0L)) %>%
    inner_join(PLAYER_INDEX, by = "player_id") %>%
    mutate(score = 2 * first_team + second_team + HOF_MVP_PTS * mvps,
           bar = if_else(position == "QB", HOF_BAR_QB, HOF_BAR_OTHER),
           qualifies = score >= bar,
           retired = last_played <= SEASON - HOF_YEARS_OUT) %>%
    arrange(desc(score), desc(first_team), first_played)
})

hof_span <- function(a, b) if_else(a == b, as.character(a), paste0(a, "\u2013", b))

# One plaque in the Hall (reuses the All-Evil tile look)
hof_tile <- function(name, headshot, chip, line1, line2 = "", pid = NA_character_, gold = FALSE,
                     purple = FALSE) {
  nm <- split_name(name)
  div(class = paste("ae-tile hof-tile", if (gold) "hof-gold", if (purple) "hof-purple"),
      div(class = "ae-pos", chip),
      pl_link(pid, headshot_img(headshot, name, "ae-headshot", 92, 66)),
      div(class = "ae-name",
          pl_link(pid, span(class = "ae-first", nm[1], thanos_icons(pid), fr_logos(pid)), span(class = "ae-last", nm[2]))),
      div(class = "ae-meta", line1),
      if (nzchar(line2)) div(class = "ae-meta hof-meta2", line2))
}

hof_grid <- function(tiles, empty_text) {
  if (!length(tiles)) return(div(class = "lb-empty", empty_text))
  div(class = "hof-grid", tiles)
}

# Players from the score-based candidates as tiles; `chip` is the label on top
hof_score_tiles <- function(df, chip, show_bar = FALSE) {
  lapply(seq_len(nrow(df)), function(i) {
    r <- df[i, ]
    hof_tile(r$player_display_name, r$headshot_url, chip,
             paste0(r$position, " \u00b7 ", hof_span(r$first_played, r$last_played)),
             paste0("Score ", r$score, if (show_bar) paste0(" (bar ", r$bar, ")"),
                    if (r$mvps > 0) paste0(" \u00b7 ", r$mvps, " MVP")),
             pid = r$player_id)
  })
}

# Who is in the Hall, who is on track, and the fan vote winners (shared by the
# Hall of Fame page and the Players page)
hof_lists <- function() {
  by_score <- HOF_CANDIDATES %>% filter(qualifies, retired)
  on_track <- HOF_CANDIDATES %>% filter(qualifies, !retired)
  # Fan vote winners who haven't already made it by the numbers
  fans <- HOF_FAN_VOTE %>%
    mutate(year = as.integer(year)) %>%
    left_join(distinct(PLAYER_INDEX, player_display_name, .keep_all = TRUE),
              by = c("player" = "player_display_name")) %>%
    filter(is.na(player_id) | !player_id %in% by_score$player_id)
  list(by_score = by_score, on_track = on_track, fans = fans)
}
HOF_LISTS <- hof_lists()

# Everyone in the Hall (by the numbers or by fan vote): they get the gold HOF badge
HOF_IDS <- unique(c(
  HOF_LISTS$by_score$player_id,
  na.omit(HOF_LISTS$fans$player_id)))

# Fan vote finalists: 10 retired players who aren't in the Hall yet.
#   - The 4 players with the most awards (Player of the Week plus the five Award
#     Race awards; ties go to evil points from the winning games/seasons).
#   - Then the player at each position (QB, RB, WR, TE, K, P) with the most
#     All-Evil team points (2 per First Team, 1 per Second Team) among whoever is
#     left; ties go to evil points in the seasons they were selected.
# Turn the Finalists card on at the top of this section when you announce them.
hof_finalists <- function() {
  acc <- ACCOLADES$reg %>% filter(season <= HOF_LAST_SEASON)
  gone <- c(HOF_CANDIDATES$player_id[HOF_CANDIDATES$qualifies & HOF_CANDIDATES$retired],
            PLAYER_INDEX$player_id[PLAYER_INDEX$player_display_name %in% HOF_FAN_VOTE$player])
  awards <- acc %>%
    filter(award %in% c("potw", "performance", "villainous", "play", "hot_hand", "goody")) %>%
    group_by(player_id) %>% summarise(awards = n(), award_pts = sum(evil_pts), .groups = "drop")
  team <- acc %>%
    filter(award == "all_evil") %>%
    group_by(player_id) %>%
    summarise(team_pts = 2 * sum(tier %in% "first") + sum(tier %in% "second"),
              team_evil = sum(evil_pts), .groups = "drop")
  pool <- PLAYER_INDEX %>%
    filter(last_played <= SEASON - HOF_YEARS_OUT, !player_id %in% gone) %>%
    left_join(awards, by = "player_id") %>% left_join(team, by = "player_id") %>%
    mutate(across(c(awards, award_pts, team_pts, team_evil), ~ replace_na(.x, 0)))
  
  most_awards <- pool %>% arrange(desc(awards), desc(award_pts)) %>% slice_head(n = 4) %>%
    mutate(how = "MOST AWARDS", note = paste(awards, "awards"))
  by_position <- bind_rows(lapply(POSITIONS, function(p) {
    pool %>% filter(position == p, !player_id %in% most_awards$player_id) %>%
      arrange(desc(team_pts), desc(team_evil)) %>% slice_head(n = 1)
  })) %>% mutate(how = paste("BEST", position), note = paste(team_pts, "team pts"))
  bind_rows(most_awards, by_position)
}

hall_of_fame_page <- function() {
  by_score <- HOF_LISTS$by_score
  on_track <- HOF_LISTS$on_track
  fans     <- HOF_LISTS$fans
  
  # Everyone in the Hall in one list, newest class first. Auto-bids are inducted
  # in the year they retired (their last season played).
  members <- bind_rows(
    by_score %>% transmute(name = player_display_name, headshot = headshot_url,
                           pid = player_id, how = "AUTO-BID", year = as.integer(last_played), order = score,
                           line1 = paste0(position, " \u00b7 ", hof_span(first_played, last_played))),
    fans %>% transmute(name = player, headshot = headshot_url, how = "FAN VOTE",
                       year = year, order = 0, pid = player_id,
                       line1 = if_else(is.na(position), "",
                                       paste0(position, " \u00b7 ", hof_span(first_played, last_played)))),
    HOF_LEAGUE_WINNERS %>% transmute(name = winner, headshot = NA_character_, pid = NA_character_,
                                     how = "LEAGUE CHAMPION", year = as.integer(season),
                                     order = 0, line1 = league)
  ) %>%
    arrange(desc(year), desc(order))
  
  member_tiles <- lapply(seq_len(nrow(members)), function(i) {
    r <- members[i, ]
    hof_tile(r$name, r$headshot, r$how, r$line1, paste("Inducted", r$year), pid = r$pid, gold = TRUE)
  })
  
  hof_head <- function(title) {
    div(class = "award-head",
        div(class = "brand-lockup brand-sm",
            span(class = "brand-year", SEASON),
            span(class = "brand-text", "Evil Fantasy Football")),
        div(class = "award-name potw-title", title))
  }
  
  div(class = "ae-wrap",
      div(class = "award-card ae-card",
          hof_head("Hall of Fame"),
          hof_blurb(),
          div(class = "hof-group", "The Inductees"),
          hof_grid(member_tiles, "No one has been inducted yet.")),
      if (HOF_SHOW_FINALISTS) {
        fin <- hof_finalists()
        div(class = "award-card ae-card",
            hof_head("Finalists"),
            div(class = "prose",
                p("Ten retired players are on the ballot. Fans vote, and one of them joins the Hall.")),
            hof_grid(lapply(seq_len(nrow(fin)), function(i) {
              r <- fin[i, ]
              hof_tile(r$player_display_name, r$headshot_url, r$how,
                       paste0(r$position, " \u00b7 ", hof_span(r$first_played, r$last_played)), r$note,
                       pid = r$player_id)
            }), "No finalists."))
      },
      div(class = "award-card ae-card",
          hof_head("On Track"),
          div(class = "prose",
              p("Still playing, but they would be in the Hall if they retired today.")),
          hof_grid(hof_score_tiles(on_track, "ON TRACK", show_bar = TRUE),
                   "Nobody active has reached the bar yet.")),
      div(class = "award-card ae-card",
          hof_head("The Non-QB Club"),
          nonqb_blurb(),
          hof_grid(lapply(seq_len(nrow(NONQB_WINS)), function(i) {
            r <- NONQB_WINS[i, ]
            hof_tile(r$player_display_name, r$headshot_url, "NON-QB CLUB",
                     paste0(r$position, " \u00b7 ", r$team),
                     paste0(r$season, " Week ", r$week, " \u00b7 ", fmt_pts(r$evil_pts), " pts"),
                     pid = r$player_id)
          }), "No non-QB has won yet.")),
      div(class = "award-card ae-card",
          hof_head("The Thanos Club"),
          thanos_club()))
}

# ---- Players: search any player ---------------------------------------------------
# Everything here is built from data already in memory (the season bundles and
# ACCOLADES), summarised once at startup so a profile is a quick lookup.

# One row per player, season and season type
PLAYER_SEASONS <- per_season("player_seasons", function(b) {
  b$scored %>%
    group_by(player_id, season, season_type) %>%
    summarise(team = last(team), games = n(), pts = sum(evil_pts), .groups = "drop")
})

# Each player's single most evil game and least evil game (regular season only,
# and with playoffs)
PLAYER_GAMES <- local({
  g <- bind_rows(lapply(ACC_SEASONS, function(y) {
    load_season(y)$scored %>% select(player_id, season, week, season_type, team, evil_pts)
  }))
  # Sort once and keep each player's first row (much faster than grouped slice_max)
  best  <- function(df) df %>% filter(!is.na(evil_pts)) %>% arrange(desc(evil_pts)) %>%
    distinct(player_id, .keep_all = TRUE)
  worst <- function(df) df %>% filter(!is.na(evil_pts)) %>% arrange(evil_pts) %>%
    distinct(player_id, .keep_all = TRUE)
  reg <- filter(g, season_type == "REG")
  list(best  = list(reg = best(reg),  post = best(g)),
       worst = list(reg = worst(reg), post = worst(g)))
})
PLAYER_BEST  <- PLAYER_GAMES$best
PLAYER_WORST <- PLAYER_GAMES$worst

# All-time records, with and without playoff games. A stat that ties one of these
# turns gold on the site.
REC <- lapply(c(reg = FALSE, post = TRUE), function(post) {
  ps <- PLAYER_SEASONS %>% filter(post | season_type == "REG")
  season_tot <- ps %>% group_by(player_id, season) %>% summarise(p = sum(pts), .groups = "drop")
  career_tot <- ps %>% group_by(player_id) %>% summarise(p = sum(pts), .groups = "drop")
  acc <- if (post) ACCOLADES$post else ACCOLADES$reg
  picks <- acc %>% filter(award == "all_evil") %>% count(player_id)
  awd <- function(k) acc$evil_pts[acc$award == k]
  list(game_max   = max((if (post) PLAYER_BEST$post else PLAYER_BEST$reg)$evil_pts, na.rm = TRUE),
       game_min   = min((if (post) PLAYER_WORST$post else PLAYER_WORST$reg)$evil_pts, na.rm = TRUE),
       season_max = max(season_tot$p, na.rm = TRUE),
       career_max = max(career_tot$p, na.rm = TRUE),
       teams_max  = max(picks$n),
       # Award Race: biggest single game / season / play / quarter ever, lowest season total
       performance = max(awd("performance"), na.rm = TRUE), villainous = max(awd("villainous"), na.rm = TRUE),
       play = max(awd("play"), na.rm = TRUE), hot_hand = max(awd("hot_hand"), na.rm = TRUE),
       goody = min(awd("goody"), na.rm = TRUE))
})

# Search box entries: "Name (POS, years)", sorted by name
PLAYER_CHOICES <- PLAYER_INDEX %>%
  arrange(player_display_name) %>%
  transmute(value = player_id,
            label = paste0(player_display_name, " (", position, ", ",
                           hof_span(first_played, last_played), ")"))

AWARD_LABELS <- c(potw = "Player of the Week",
                  performance = "Rex Grossman Performance of the Year",
                  villainous = "Jon Kitna Most Villainous Player",
                  play = "Jalen Hurts Play of the Year",
                  hot_hand = "Carson Palmer Hot Hand Award",
                  goody = "Goody Two-Shoes",
                  equilibrium = "Thanos's Strongest Soldier Award",
                  first = "First Team All-Evil", second = "Second Team All-Evil")
AWARD_SHORT <- c(potw = "POTW", performance = "Performance", villainous = "MVP",
                 play = "Play", hot_hand = "Hot Hand", goody = "Goody",
                 equilibrium = "Strongest Soldier",
                 first = "1st Team", second = "2nd Team")

# c(2008, 2008, 2010) -> "2008 ×2, 2010"
tally_text <- function(x) {
  t <- table(x)
  paste0(names(t), ifelse(t > 1, paste0(" \u00d7", t), ""), collapse = ", ")
}

# Where a player stands with the Hall of Fame (NULL if nowhere)
hof_status_for <- function(pid, name) {
  L <- HOF_LISTS
  if (pid %in% L$by_score$player_id) {
    yr <- L$by_score$last_played[L$by_score$player_id == pid]
    return(paste0("Hall of Fame \u00b7 Auto-Bid \u00b7 Inducted ", yr))
  }
  if (name %in% L$fans$player) {
    return(paste0("Hall of Fame \u00b7 Fan Vote \u00b7 Inducted ", L$fans$year[L$fans$player == name][1]))
  }
  if (pid %in% L$on_track$player_id) return("On track for the Hall of Fame")
  NULL
}

stat_box <- function(label, value, sub = NULL, record = FALSE) {
  div(class = paste("pl-stat", if (record) "is-record"),
      div(class = "pl-stat-value", value),
      div(class = "pl-stat-label", label),
      if (!is.null(sub)) div(class = "pl-stat-sub", sub),
      if (record) div(class = "pl-stat-sub pl-record-tag", "\u2605 All-time record"))
}

# The profile card for one player. post = TRUE includes playoff games.
player_profile <- function(pid, post, acc) {
  info <- PLAYER_INDEX[PLAYER_INDEX$player_id == pid, ]
  if (!nrow(info)) return(div(class = "lb-empty", "Player not found."))
  
  seasons <- PLAYER_SEASONS %>%
    filter(player_id == pid, post | season_type == "REG") %>%
    group_by(season) %>%
    summarise(team = last(team), games = sum(games), pts = sum(pts), .groups = "drop") %>%
    arrange(desc(season))
  best  <- (if (post) PLAYER_BEST$post  else PLAYER_BEST$reg)  %>% filter(player_id == pid)
  worst <- (if (post) PLAYER_WORST$post else PLAYER_WORST$reg) %>% filter(player_id == pid)
  rec   <- if (post) REC$post else REC$reg
  
  # Awards and All-Evil selections, one "kind" per row
  mine <- acc %>% filter(player_id == pid, award != "all_evil_dst") %>%
    mutate(kind = if_else(award == "all_evil", tier, award))
  kinds <- intersect(names(AWARD_LABELS), mine$kind)
  n_teams  <- sum(mine$award == "all_evil")
  
  by_season <- mine %>% group_by(season) %>%
    summarise(txt = paste(vapply(unique(kind), function(k) {
      n <- sum(kind == k); paste0(AWARD_SHORT[[k]], if (n > 1) paste0(" \u00d7", n))
    }, character(1)), collapse = ", "), .groups = "drop")
  seasons <- left_join(seasons, by_season, by = "season")
  
  total_pts <- sum(seasons$pts); total_games <- sum(seasons$games)
  status <- hof_status_for(pid, info$player_display_name)
  nm <- split_name(info$player_display_name)
  
  div(class = "award-card ae-card pl-card",
      div(class = "pl-head",
          headshot_img(info$headshot_url, info$player_display_name, "pl-headshot", 150, 110),
          div(class = "pl-id",
              div(class = "lb-name pl-name",
                  span(class = "lb-first", nm[1], hof_badge(pid)), span(class = "lb-last", nm[2])),
              div(class = "pl-sub", paste0(info$position, " \u00b7 ", info$team, " \u00b7 ",
                                           hof_span(info$first_played, info$last_played))),
              if (!is.null(status)) div(class = paste("pl-badge", if (startsWith(status, "Hall of Fame")) "is-hof"), status))),
      div(class = "pl-stats",
          stat_box("Career evil pts", fmt_pts(total_pts), record = is_rec(total_pts, rec$career_max)),
          stat_box("Games", total_games),
          stat_box("Pts / game", if (total_games) fmt_pts(total_pts / total_games) else "\u2014"),
          stat_box("Best game", if (nrow(best)) fmt_pts(best$evil_pts) else "\u2014",
                   if (nrow(best)) paste0(best$season, " Week ", best$week),
                   record = nrow(best) > 0 && is_rec(best$evil_pts, rec$game_max)),
          stat_box("Worst game", if (nrow(worst)) fmt_pts(worst$evil_pts) else "\u2014",
                   if (nrow(worst)) paste0(worst$season, " Week ", worst$week),
                   record = nrow(worst) > 0 && is_rec(worst$evil_pts, rec$game_min)),
          stat_box("All-Evil teams", n_teams, record = n_teams > 0 && n_teams == rec$teams_max)),
      div(class = "hof-group", "Awards & Honors"),
      if (length(kinds)) {
        div(class = "pl-awards", lapply(kinds, function(k) {
          s <- mine$season[mine$kind == k]
          div(class = "pl-award",
              span(class = "pl-award-name", AWARD_LABELS[[k]],
                   if (length(s) > 1) span(class = "pl-award-n", paste0(" \u00d7", length(s)))),
              span(class = "pl-award-years", tally_text(sort(s))))
        }))
      } else div(class = "lb-empty", "No awards or All-Evil selections yet."),
      div(class = "hof-group", "Season by Season"),
      tags$table(class = "pl-table",
                 tags$thead(tags$tr(lapply(c("Season", "Team", "Games", "Evil pts", "Pts / game", "Honors"),
                                           tags$th))),
                 tags$tbody(lapply(seq_len(nrow(seasons)), function(i) {
                   r <- seasons[i, ]
                   tags$tr(tags$td(r$season), tags$td(r$team), tags$td(r$games),
                           tags$td(class = if (is_rec(r$pts, rec$season_max)) "is-record",
                                   title = if (is_rec(r$pts, rec$season_max)) "All-time record: most evil season",
                                   fmt_pts(r$pts)),
                           tags$td(fmt_pts(r$pts / r$games)),
                           tags$td(class = "pl-honors", if (is.na(r$txt)) "" else r$txt))
                 }))),
      div(class = "award-note", paste0("Regular season",
                                       if (post) " and playoffs" else "",
                                       ". ", SEASON, " counts as it stands. All-time records get the gold they deserve.")))
}

players_page <- function() {
  div(class = "ae-wrap",
      div(class = "season-picker pl-search",
          tags$label(`for` = "player_pick", "Player"),
          selectizeInput("player_pick", label = NULL, choices = NULL, width = "380px",
                         options = list(placeholder = "Search for any player...",
                                        onInitialize = I("function() { this.setValue(\"\"); }"),
                                        maxOptions = 40))),
      uiOutput("player_profile"))
}

# ---- Teams: a team's season, and franchise records ---------------------------------
# Everything is credited to the team a player was on in that game, so a player's
# franchise totals only count the games he played for that franchise. Teams that
# moved keep one franchise (St. Louis Rams -> LA, San Diego -> LAC, Oakland -> LV).

MOVED <- c(STL = "LA", SD = "LAC", OAK = "LV")
franchise_of <- function(team) coalesce(unname(MOVED[team]), team)

# Evil points by category (see score_games() in scoring.R)
CAT_COLS <- c(pass_pts = "Passing", rush_pts = "Rushing", rec_pts = "Receiving",
              misc_pts = "Misc.", st_pts = "Special Teams")

# Every game, D/ST game, play and quarter of every season, tagged with its franchise
fr_bind <- function(part, cols) {
  df <- bind_rows(lapply(ACC_SEASONS, function(y) {
    d <- load_season(y)[[part]]
    if (is.null(d) || !nrow(d)) return(NULL)
    d %>% mutate(season = y) %>% select(any_of(cols))
  }))
  for (col in setdiff(cols, names(df))) df[[col]] <- NA
  mutate(df, franchise = franchise_of(team))
}
BASE_COLS   <- c("season", "week", "season_type", "player_id", "player_display_name",
                 "position", "team", "headshot_url", "evil_pts")
FR_GAMES    <- fr_bind("scored",   c(BASE_COLS, names(CAT_COLS)))
FR_DST      <- fr_bind("dst",      c("season", "week", "season_type", "team", "opp", "evil_pts"))
FR_PLAYS    <- fr_bind("plays",    c(BASE_COLS, "qtr"))
FR_QUARTERS <- fr_bind("quarters", c(BASE_COLS, "qtr"))

# Seasons whose files predate the Teams page: no category breakdown, and only
# the league's top plays and quarters were kept (run build_seasons.R to fix)
OLD_FORMAT <- ACC_SEASONS[vapply(ACC_SEASONS, function(y) {
  y != SEASON && !isTRUE(load_season(y)$format >= 2)
}, logical(1))]

# Player of the Week winners of every season (regular season only)
# Each franchise's all-time evil points leader (regular season, only games played
# for that franchise). They get the team's logo next to their name across the site.
FR_LEADERS <- FR_GAMES %>%
  filter(season_type == "REG", !is.na(franchise), !is.na(evil_pts)) %>%
  group_by(franchise, player_id) %>%
  summarise(pts = sum(evil_pts), .groups = "drop") %>%
  group_by(franchise) %>%
  slice_max(pts, n = 1, with_ties = FALSE) %>%
  ungroup()

ALL_POTW <- ALL_POTW %>% mutate(franchise = franchise_of(team))

# Team dropdown: the 32 franchises, by full name
TEAM_CHOICES <- TEAMS %>%
  filter(!team %in% names(MOVED)) %>%
  arrange(team_name) %>%
  { setNames(.$team, .$team_name) }

# A team's name in a given season ("St. Louis Rams" in 2010, "Los Angeles Rams" now)
team_name_in <- function(fr, yr) {
  code <- unique(FR_DST$team[FR_DST$franchise == fr & FR_DST$season == yr])
  code <- if (length(code)) code[1] else fr
  coalesce(TEAMS$team_name[match(code, TEAMS$team)], fr)
}
team_logo <- function(fr) TEAMS$team_logo_espn[match(fr, TEAMS$team)]

# Seasons a franchise has data for, newest first
team_seasons <- function(fr) {
  sort(unique(c(FR_GAMES$season[FR_GAMES$franchise == fr],
                FR_DST$season[FR_DST$franchise == fr])), decreasing = TRUE)
}

team_head <- function(fr, title, sub) {
  div(class = "pl-head",
      img(class = "pl-headshot tm-logo", src = team_logo(fr), alt = title),
      div(class = "pl-id",
          div(class = "lb-name pl-name", span(class = "lb-last", title)),
          div(class = "pl-sub", sub)))
}

# One team's season: every player's evil points by category, plus the D/ST
team_season_card <- function(fr, yr, post) {
  keep <- function(df) filter(df, franchise == fr, season == yr, post | season_type == "REG")
  players <- keep(FR_GAMES) %>%
    arrange(week) %>%
    group_by(player_id) %>%
    summarise(player_display_name = last(player_display_name), position = last(position),
              games = n(), across(all_of(names(CAT_COLS)), ~ sum(.x)),
              evil_pts = sum(evil_pts), .groups = "drop") %>%
    arrange(desc(evil_pts))
  dst <- keep(FR_DST)
  dst_pts <- sum(dst$evil_pts)
  has_cats <- !anyNA(players[names(CAT_COLS)])
  name <- team_name_in(fr, yr)
  
  if (!nrow(players) && !nrow(dst)) {
    return(div(class = "award-card ae-card pl-card",
               div(class = "lb-empty", paste0("No ", yr, " games for the ", name, " yet."))))
  }
  
  num <- function(x) tags$td(class = "tm-num", fmt_pts(x))
  dash <- tags$td(class = "tm-num tm-dim", "—")
  cat_cells <- function(r) {
    if (has_cats) lapply(names(CAT_COLS), function(col) num(r[[col]]))
    else lapply(CAT_COLS, function(x) dash)
  }
  top <- if (nrow(players)) players[1, ] else NULL
  
  div(class = "award-card ae-card pl-card",
      team_head(fr, name, paste0(yr, if (post) " · with playoffs" else " · regular season")),
      div(class = "pl-stats",
          stat_box("Team evil pts", fmt_pts(sum(players$evil_pts) + dst_pts)),
          stat_box("Player evil pts", fmt_pts(sum(players$evil_pts))),
          stat_box("D/ST evil pts", if (nrow(dst)) fmt_pts(dst_pts) else "—",
                   if (nrow(dst)) paste(nrow(dst), "games")),
          stat_box("Most evil player", if (is.null(top)) "—" else fmt_pts(top$evil_pts),
                   if (!is.null(top)) top$player_display_name)),
      div(class = "hof-group", "Evil Points by Player"),
      div(class = "tm-scroll",
          tags$table(class = "pl-table tm-table",
                     tags$thead(tags$tr(
                       tags$th("Player"), tags$th("Pos"), tags$th(class = "tm-num", "G"),
                       lapply(c(CAT_COLS, "Defense"), function(x) tags$th(class = "tm-num", x)),
                       tags$th(class = "tm-num", "Total"))),
                     tags$tbody(
                       lapply(seq_len(nrow(players)), function(i) {
                         r <- players[i, ]
                         tags$tr(tags$td(pl_link(r$player_id, r$player_display_name), hof_badge(r$player_id)),
                                 tags$td(r$position), tags$td(class = "tm-num", r$games),
                                 cat_cells(r), dash,
                                 tags$td(class = "tm-num tm-total", fmt_pts(r$evil_pts)))
                       }),
                       if (nrow(dst)) tags$tr(class = "tm-dst",
                                              tags$td(paste(coalesce(TEAM_NICK[[fr]], fr), "D/ST")),
                                              tags$td("D/ST"), tags$td(class = "tm-num", nrow(dst)),
                                              lapply(CAT_COLS, function(x) dash), num(dst_pts),
                                              tags$td(class = "tm-num tm-total", fmt_pts(dst_pts)))),
                     tags$tfoot(tags$tr(
                       tags$td("Team total"), tags$td(""), tags$td(""),
                       if (has_cats) lapply(names(CAT_COLS), function(col) num(sum(players[[col]])))
                       else lapply(CAT_COLS, function(x) dash),
                       num(dst_pts),
                       tags$td(class = "tm-num tm-total", fmt_pts(sum(players$evil_pts) + dst_pts)))))),
      div(class = "award-note",
          if (!has_cats) paste0("The category breakdown for ", yr, " appears once build_seasons.R is re-run. "),
          "Misc. covers fumbles, return touchdowns and the team-loss point; Special Teams is kicking and punting. ",
          "D/ST units are scored as a whole."))
}

# Franchise records: the site's boards, counting only what happened for this franchise
fr_card <- function(title, subtitle, body, note = NULL) {
  div(class = "award-card",
      div(class = "award-head",
          div(class = "brand-lockup brand-sm",
              span(class = "brand-year", SEASON),
              span(class = "brand-text", "Evil Fantasy Football")),
          div(class = "award-name", title),
          div(class = "award-sub", subtitle)),
      body,
      if (!is.null(note)) div(class = "award-note", note))
}

team_records <- function(fr, post, acc, rec) {
  mine <- function(df) filter(df, franchise == fr, post | season_type == "REG")
  games <- mine(FR_GAMES)
  nick  <- coalesce(TEAM_NICK[[fr]], fr)
  yrs   <- function(a, b) hof_span(a, b)
  dst_name <- function(df) mutate(df, name = paste(nick, "D/ST"), headshot = team_logo(fr),
                                  first = unname(TEAM_LOC[team]), last = paste(nick, "D/ST"),
                                  logo = TRUE)
  
  seasons <- games %>%
    arrange(week) %>%
    group_by(player_id, season) %>%
    summarise(player_display_name = last(player_display_name), position = last(position),
              headshot_url = last(headshot_url), games = n(), evil_pts = sum(evil_pts),
              .groups = "drop")
  season_meta <- function(df) paste0(df$position, " · ", df$season, " · ", df$games, " games")
  
  b_games <- games %>% top_games() %>%
    transmute(name = player_display_name, headshot = headshot_url, pts = evil_pts, pid = player_id,
              record = is_rec(evil_pts, rec$game_max),
              meta = paste0(position, " · ", season, " Week ", week))
  b_seasons <- seasons %>% top_games() %>%
    transmute(name = player_display_name, headshot = headshot_url, pts = evil_pts, pid = player_id,
              record = is_rec(evil_pts, rec$season_max), meta = season_meta(.))
  b_careers <- games %>%
    arrange(season, week) %>%
    group_by(player_id) %>%
    summarise(player_display_name = last(player_display_name), position = last(position),
              headshot_url = last(headshot_url[!is.na(headshot_url)]), games = n(),
              first_season = min(season), last_season = max(season), evil_pts = sum(evil_pts),
              .groups = "drop") %>%
    top_games() %>%
    transmute(name = player_display_name, headshot = headshot_url, pts = evil_pts, pid = player_id,
              meta = paste0(position, " · ", yrs(first_season, last_season), " · ", games, " games"))
  pq <- function(df, rec_val) {
    mine(df) %>% top_games() %>%
      transmute(name = player_display_name, headshot = headshot_url, pts = evil_pts, pid = player_id,
                record = is_rec(evil_pts, rec_val),
                meta = paste0(position, " · ", season, " Week ", as.integer(week), " · ", qtr_label(qtr)))
  }
  b_goody <- seasons %>% arrange(evil_pts) %>% slice_head(n = 5) %>%
    transmute(name = player_display_name, headshot = headshot_url, pts = evil_pts, pid = player_id,
              record = evil_pts <= rec$goody + 1e-6, meta = season_meta(.))
  # Win counts: most Player of the Week wins / All-Evil selections with this franchise
  count_board <- function(df, meta_fn) {
    df %>%
      arrange(season) %>%
      group_by(player_id) %>%
      summarise(player_display_name = last(player_display_name), position = last(position),
                headshot_url = last(headshot_url[!is.na(headshot_url)]),
                wins = n(), pts = sum(evil_pts), firsts = sum(tier %in% "first"),
                seconds = sum(tier %in% "second"), first_season = min(season),
                last_season = max(season), .groups = "drop") %>%
      arrange(desc(wins), desc(pts)) %>% slice_head(n = 5) %>%
      transmute(name = player_display_name, headshot = headshot_url, pts = wins, pid = player_id,
                meta = meta_fn(.))
  }
  b_potw <- ALL_POTW %>% filter(franchise == fr) %>% mutate(tier = NA_character_) %>%
    count_board(function(d) paste0(d$position, " · ", yrs(d$first_season, d$last_season)))
  b_allevil <- acc %>% filter(award == "all_evil", franchise_of(team) == fr) %>%
    count_board(function(d) paste0(d$position, " · ", d$firsts, "× 1st · ",
                                   d$seconds, "× 2nd · ", yrs(d$first_season, d$last_season)))
  dst <- mine(FR_DST)
  b_dst_games <- dst %>% top_games() %>% dst_name() %>%
    transmute(name, headshot, pts = evil_pts, first, last, logo,
              meta = paste0(season, " Week ", week, " vs ", opp))
  b_dst_seasons <- dst %>% group_by(season, team) %>%
    summarise(games = n(), evil_pts = sum(evil_pts), .groups = "drop") %>%
    top_games() %>% dst_name() %>%
    transmute(name, headshot, pts = evil_pts, first, last, logo,
              meta = paste0(season, " · ", games, " games"))
  
  pq_note <- if (length(OLD_FORMAT)) {
    paste0("Re-run build_seasons.R to fill in every season; until then some older seasons only count ",
           "plays that made the league-wide top 25.")
  }
  
  div(class = "award-grid tm-records",
      fr_card(nick, "Single Games", award_list(b_games)),
      fr_card(nick, "Single Seasons", award_list(b_seasons),
              note = "Only the games played for this franchise count toward a season."),
      fr_card(nick, "Quarters", award_list(pq(FR_QUARTERS, rec$hot_hand)), note = pq_note),
      fr_card(nick, "Plays", award_list(pq(FR_PLAYS, rec$play)),
              note = paste(c("Plays with a blocked punt are excluded.", pq_note), collapse = " ")),
      fr_card(nick, "Franchise Points Leaders", award_list(b_careers),
              note = "Career evil points, counting only games played for this franchise."),
      fr_card(nick, "Goody Two-Shoes", award_list(b_goody),
              note = "Lowest season total with this franchise."),
      fr_card(nick, "Player of the Week", award_list(b_potw, whole = TRUE),
              note = "Most wins while playing for this franchise."),
      fr_card(nick, "All-Evil Team", award_list(b_allevil, whole = TRUE),
              note = "First and Second Team selections, credited to the team a player finished the season with."),
      fr_card(nick, "D/ST Single Games", award_list(b_dst_games)),
      fr_card(nick, "D/ST Single Seasons", award_list(b_dst_seasons)))
}

teams_page <- function() {
  div(class = "ae-wrap",
      div(class = "season-picker pl-search tm-pickers",
          tags$label(`for` = "team_pick", "Team"),
          selectizeInput("team_pick", label = NULL, choices = TEAM_CHOICES, width = "280px",
                         options = list(placeholder = "Search for a team...",
                                        onInitialize = I("function() { this.setValue(\"\"); }"))),
          tags$label(`for` = "team_view", "Show"),
          selectInput("team_view", label = NULL,
                      choices = c("Season" = "season", "Franchise Records" = "records"),
                      selectize = FALSE, width = "auto"),
          conditionalPanel("input.team_view == 'season'", class = "tm-season",
                           tags$label(`for` = "team_season", "Season"),
                           selectInput("team_season", label = NULL, choices = SEASON_CHOICES,
                                       selected = SEASON, selectize = FALSE, width = "auto"))),
      uiOutput("team_page"))
}

award_list <- function(df, whole = FALSE) {
  if (!nrow(df)) return(leaderboard(df, whole = whole))
  tagList(
    leaderboard(df[1, , drop = FALSE], whole = whole),
    if (nrow(df) > 1) tags$details(
      class = "more",
      tags$summary(span(class = "when-closed", "Show 2–5"),
                   span(class = "when-open", "Hide 2–5")),
      leaderboard(df[-1, , drop = FALSE], start_rank = 2, whole = whole)))
}

ui <- navbarPage(
  title = span(class = "nav-brand", "Evil Fantasy Football"),
  windowTitle = paste0("Evil Fantasy Football ", SEASON),
  id = "page",
  inverse = TRUE,
  selected = "About",        # page shown when the app opens
  theme = bslib::bs_theme(version = 5, bg = "#0b0b0b", fg = "#ece3cf",
                          primary = "#8e1b1f"),
  
  header = tagList(
    tags$head(
      # Updates the script year on a page's cards when its season dropdown changes
      tags$script(HTML("Shiny.addCustomMessageHandler('setSeasonLabel', function(m) {
        document.querySelectorAll('.' + m.cls).forEach(function(el) { el.textContent = m.text; });
      });
      // Clicking any player's name or headshot opens their page on the Players tab
      document.addEventListener('click', function(e) {
        var a = e.target.closest('.pl-link');
        if (!a) return;
        e.preventDefault();
        Shiny.setInputValue('goto_player', a.getAttribute('data-pid'), {priority: 'event'});
      });")),
      tags$link(rel = "preconnect", href = "https://fonts.googleapis.com"),
      tags$link(rel = "stylesheet", href = paste0(
        "https://fonts.googleapis.com/css2?family=Grenze+Gotisch:wght@500;700;800",
        "&family=Great+Vibes&family=Oswald:wght@400;500;600;700",
        "&family=Libre+Baskerville:wght@700&family=IM+Fell+English:ital@0;1&display=swap")),
      tags$link(rel = "stylesheet",
                href = paste0("evil.css?v=", as.integer(file.mtime("www/evil.css"))))
    ),
    div(
      class = "hero",
      div(class = "brand-lockup brand-lg",
          span(class = "brand-year", SEASON),
          span(class = "brand-text", "Evil Fantasy Football")),
      # Hero logo: meatball-sub football (efb.png with the white background removed)
      if (file.exists("www/efb_logo.png")) img(class = "hero-logo", src = "efb_logo.png",
                                               alt = "Evil Fantasy Football logo"),
      div(class = "hero-tagline", "May the worst team win."),
      div(class = "hero-controls",
          checkboxInput("include_post", "Include playoff games", value = FALSE),
          span(class = "hero-updated",
               paste0("Data through week ", latest_week, " \u00b7 How bad can they possibly be?")))
    )
  ),
  
  footer = potw_footer(),
  
  # About the league and the rules come first in the menu
  tabPanel("About", about_page()),
  tabPanel("How to Score", how_to_score_page()),
  
  # Look up any player: career evil stats, awards and honors
  tabPanel("Players", players_page()),
  
  # Look up any team: a season's evil stats by player, or franchise records
  tabPanel("Teams", teams_page()),
  
  # Everyone, all positions combined
  tabPanel(
    "Award Race",
    season_picker("season_race"),
    div(class = "award-grid",
        award_card("Rex Grossman",  "Performance of the Year", "single_all", year_class = "yr-race"),
        award_card("Jon Kitna",     "Most Villainous Player",  "total_all",  year_class = "yr-race"),
        award_card("Jalen Hurts",   "Play of the Year",        "play_all",   year_class = "yr-race",
                   note = "Plays with a blocked punt are excluded."),
        award_card("Carson Palmer", "Hot Hand Award",          "quarter_all", year_class = "yr-race",
                   note = "Most evil points in a single quarter."),
        award_card("Goody Two-Shoes", "Least Evil Player",     "goody_all",  year_class = "yr-race",
                   note = "Lowest season total. The least evil player in football."),
        award_card("Thanos's", "Strongest Soldier Award", "equilibrium_all", year_class = "yr-race",
                   note = paste0("Smallest gap between evil points and ESPN PPR points. A full season takes at least ",
                                 EQ_MIN[["ppr"]], " PPR points and a regular workload.")))
  ),
  
  # Weekly winners
  tabPanel("Player of the Week", potw_page()),
  
  # The best team of evil: First and Second Team, lined up like a football team
  tabPanel(
    "All-Evil Team",
    div(class = "ae-wrap",
        all_evil_pickers(),
        uiOutput("all_evil"))
  ),
  
  # Who has won each award the most, across every season
  tabPanel(
    "Accolades",
    div(class = "award-grid",
        award_card("Player of the Week",  "Most Wins",              "acc_potw"),
        award_card("Rex Grossman",        "Performance of the Year", "acc_performance"),
        award_card("Jon Kitna",           "Most Villainous Player",  "acc_villainous"),
        award_card("Jalen Hurts",         "Play of the Year",        "acc_play"),
        award_card("Carson Palmer",       "Hot Hand Award",          "acc_hot_hand"),
        award_card("Goody Two-Shoes",     "Least Evil Player",       "acc_goody"),
        award_card("Thanos's",            "Strongest Soldier Award", "acc_equilibrium"),
        award_card("All-Evil Team",       "Most Selections",         "acc_all_evil",
                   note = "First and Second Team selections combined."),
        award_card("All-Evil D/ST",       "Most Selections",         "acc_all_evil_dst",
                   note = "Team defenses, counted by franchise. Moved teams keep one record.")),
    div(class = "award-note history-note",
        paste0("Wins since 1999, with ", SEASON, " counted as it stands. ",
               "Ties go to the evil points from the games or seasons won ",
               "(the lowest total for Goody Two-Shoes, the smallest gap for Thanos's Strongest Soldier)."))
  ),
  
  # All-time boards since 1999
  tabPanel(
    "History",
    history_intro(),
    div(class = "award-grid",
        award_card("All-Time", "Single Games",   "hist_games"),
        award_card("All-Time", "Single Seasons", "hist_seasons"),
        award_card("All-Time", "Quarters",       "hist_quarters"),
        award_card("All-Time", "Plays",          "hist_plays",
                   note = "Plays with a blocked punt are excluded."),
        award_card("All-Time", "Points Leaders", "hist_careers",
                   note = "Career evil points since 1999."),
        award_card("Playoffs", "Wild Card",               "round_wc"),
        award_card("Playoffs", "Divisional",              "round_div"),
        award_card("Playoffs", "Conference Championship", "round_conf"),
        award_card("Playoffs", "Super Bowl",              "round_sb",
                   note = "Playoff games are always included here, whatever the checkbox says.")),
    div(class = "award-note history-note",
        paste0("Every season since 1999, including ", SEASON, " so far."))
  ),
  
  # The Hall: inducted by score, fan vote and league champions, plus who is on track
  tabPanel("Hall of Fame", hall_of_fame_page())
)

# ---- Server ----------------------------------------------------------------

server <- function(input, output, session) {
  
  reg_only <- function(df) {
    if (isTRUE(input$include_post)) df else filter(df, season_type == "REG")
  }
  
  # ---- Season dropdowns (Award Race, All-Evil Team, Player of the Week) ----
  # Each page has its own dropdown; no dropdown (or none picked yet) = current season.
  pick_season <- function(x) if (is.null(x) || !nzchar(x)) SEASON else as.integer(x)
  race_data <- reactive(load_season(pick_season(input$season_race)))
  allevil_data <- reactive(load_season(pick_season(input$season_allevil)))
  potw_data <- reactive(load_season(pick_season(input$season_potw)))
  
  for (pg in c("race", "potw")) {
    local({
      id <- paste0("season_", pg); cls <- paste0("yr-", pg)
      observeEvent(input[[id]], {
        session$sendCustomMessage("setSeasonLabel",
                                  list(cls = cls, text = as.character(pick_season(input[[id]]))))
      })
    })
  }
  
  # ---- Player of the Week ----
  output$potw_grid <- renderUI(potw_grid(potw_data()))
  
  # ---- Award Race ----
  output$single_all <- renderUI({
    top_games(reg_only(race_data()$scored)) %>%
      transmute(name = player_display_name, headshot = headshot_url, pts = evil_pts,
                pid = player_id, record = is_rec(evil_pts, rec_now()$performance),
                meta = paste0(position, " \u00b7 ", team, " \u00b7 Week ", week)) %>%
      award_list()
  })
  
  output$total_all <- renderUI({
    top_totals(reg_only(race_data()$scored)) %>%
      transmute(name = player_display_name, headshot = headshot_url, pts = evil_pts,
                pid = player_id, record = is_rec(evil_pts, rec_now()$villainous),
                meta = paste0(position, " \u00b7 ", team, " \u00b7 ", games, " games")) %>%
      award_list()
  })
  
  output$play_all <- renderUI({
    top_games(reg_only(race_data()$plays)) %>%
      transmute(name = player_display_name, headshot = headshot_url, pts = evil_pts,
                pid = player_id, record = is_rec(evil_pts, rec_now()$play),
                meta = paste0(position, " \u00b7 ", team, " \u00b7 Week ", as.integer(week),
                              " \u00b7 ", qtr_label(qtr))) %>%
      award_list()
  })
  
  output$quarter_all <- renderUI({
    top_games(reg_only(race_data()$quarters)) %>%
      transmute(name = player_display_name, headshot = headshot_url, pts = evil_pts,
                pid = player_id, record = is_rec(evil_pts, rec_now()$hot_hand),
                meta = paste0(position, " \u00b7 ", team, " \u00b7 Week ", as.integer(week),
                              " \u00b7 ", qtr_label(qtr))) %>%
      award_list()
  })
  
  # ---- Goody Two-Shoes: lowest season total ----
  output$goody_all <- renderUI({
    top_totals(reg_only(race_data()$scored), lowest = TRUE) %>%
      transmute(name = player_display_name, headshot = headshot_url, pts = evil_pts,
                pid = player_id, record = evil_pts <= rec_now()$goody + 1e-6,
                meta = paste0(position, " \u00b7 ", team, " \u00b7 ", games, " games")) %>%
      award_list()
  })
  
  # ---- Thanos's Strongest Soldier: smallest gap between evil and PPR points ----
  output$equilibrium_all <- renderUI({
    b <- race_data()
    if (all(is.na(b$scored$ppr_pts))) {
      return(div(class = "lb-empty", "Run build_seasons.R once to add PPR scores to past seasons."))
    }
    if (b$season %in% NO_TARGET_SEASONS) {
      note <- div(class = "award-note", "Quarterbacks and kickers only: targets weren't recorded this season.")
    } else note <- NULL
    tagList(
      equilibrium_race(b, isTRUE(input$include_post)) %>%
        slice_head(n = 5) %>%
        transmute(name = player_display_name, headshot = headshot_url, pts = evil_pts,
                  pid = player_id, record = gap == 0,   # a perfect tie can't be beaten
                  meta = paste0(position, " \u00b7 ", team, " \u00b7 ", fmt_pts(evil), " evil, ",
                                fmt_pts(ppr), " PPR")) %>%
        award_list(),
      note)
  })
  
  # ---- Accolades: most wins of each award ----
  rec_now <- reactive(if (isTRUE(input$include_post)) REC$post else REC$reg)
  accolades <- reactive(if (isTRUE(input$include_post)) ACCOLADES$post else ACCOLADES$reg)
  for (key in c("potw", "performance", "villainous", "play", "hot_hand", "goody", "equilibrium",
                "all_evil", "all_evil_dst")) {
    local({
      k <- key
      output[[paste0("acc_", k)]] <- renderUI({
        accolade_board(accolades(), k, lowest = k %in% c("goody", "equilibrium")) %>% award_list(whole = TRUE)
      })
    })
  }
  
  # ---- Players: search ----
  updateSelectizeInput(session, "player_pick",
                       choices = setNames(PLAYER_CHOICES$value, PLAYER_CHOICES$label),
                       selected = "", server = TRUE)
  # A clicked name anywhere on the site: pick that player and jump to the Players tab
  observeEvent(input$goto_player, {
    updateSelectizeInput(session, "player_pick",
                         choices = setNames(PLAYER_CHOICES$value, PLAYER_CHOICES$label),
                         selected = input$goto_player, server = TRUE)
    updateNavbarPage(session, "page", selected = "Players")
  })
  output$player_profile <- renderUI({
    pid <- input$player_pick
    if (is.null(pid) || !nzchar(pid)) {
      return(div(class = "lb-empty", "Search for a player to see their evil stats and awards."))
    }
    player_profile(pid, isTRUE(input$include_post), accolades())
  })
  
  # ---- Teams: a season, or franchise records ----
  # The Season dropdown only lists seasons the chosen franchise played
  observeEvent(input$team_pick, {
    fr <- input$team_pick
    if (is.null(fr) || !nzchar(fr)) return()
    yrs <- team_seasons(fr)
    keep <- if (isTRUE(as.integer(input$team_season) %in% yrs)) input$team_season else yrs[1]
    updateSelectInput(session, "team_season",
                      choices = setNames(yrs, if_else(yrs == SEASON, paste0(yrs, " (current)"),
                                                      as.character(yrs))),
                      selected = keep)
  })
  output$team_page <- renderUI({
    fr <- input$team_pick
    if (is.null(fr) || !nzchar(fr)) {
      return(div(class = "lb-empty", "Search for a team to see its players' evil stats and franchise records."))
    }
    post <- isTRUE(input$include_post)
    if (identical(input$team_view, "records")) {
      tagList(
        div(class = "award-card ae-card pl-card",
            team_head(fr, TEAMS$team_name[match(fr, TEAMS$team)],
                      paste0("Franchise records · ", min(team_seasons(fr)), "–", SEASON,
                             if (post) " · with playoffs" else " · regular season"))),
        team_records(fr, post, accolades(), rec_now()))
    } else {
      yr <- pick_season(input$team_season)
      team_season_card(fr, yr, post)
    }
  })
  
  # ---- History (all-time, 1999 onward + current season) ----
  HIST_COLS <- c("season", "week", "season_type", "qtr", "player_id", "player_display_name",
                 "position", "team", "headshot_url", "evil_pts")
  hist_cols <- function(df) select(df, any_of(HIST_COLS))
  history_missing <- function() {
    div(class = "lb-empty", "Run build_history.R once to build the all-time history.")
  }
  hist_board <- function(past, current) {
    bind_rows(hist_cols(past), hist_cols(current)) %>% reg_only() %>% top_games()
  }
  
  output$hist_games <- renderUI({
    if (is.null(HISTORY)) return(history_missing())
    hist_board(HISTORY$games, scored) %>%
      transmute(name = player_display_name, headshot = headshot_url, pts = evil_pts,
                pid = player_id, record = is_rec(evil_pts, max(evil_pts)),
                meta = paste0(position, " \u00b7 ", team, " \u00b7 ", season, " Week ", week)) %>%
      award_list()
  })
  
  output$hist_seasons <- renderUI({
    if (is.null(HISTORY)) return(history_missing())
    post <- isTRUE(input$include_post)
    past <- if (post) HISTORY$seasons_all else HISTORY$seasons_reg
    bind_rows(past, season_totals(scored, post = post)) %>%
      top_games() %>%
      transmute(name = player_display_name, headshot = headshot_url, pts = evil_pts,
                pid = player_id, record = is_rec(evil_pts, max(evil_pts)),
                meta = paste0(position, " \u00b7 ", team, " \u00b7 ", season,
                              " \u00b7 ", games, " games")) %>%
      award_list()
  })
  
  output$hist_quarters <- renderUI({
    if (is.null(HISTORY)) return(history_missing())
    hist_board(HISTORY$quarters, quarter_scores) %>%
      transmute(name = player_display_name, headshot = headshot_url, pts = evil_pts,
                pid = player_id, record = is_rec(evil_pts, max(evil_pts)),
                meta = paste0(position, " \u00b7 ", team, " \u00b7 ", season, " Week ",
                              as.integer(week), " \u00b7 ", qtr_label(qtr))) %>%
      award_list()
  })
  
  output$hist_plays <- renderUI({
    if (is.null(HISTORY)) return(history_missing())
    hist_board(HISTORY$plays, play_scores) %>%
      transmute(name = player_display_name, headshot = headshot_url, pts = evil_pts,
                pid = player_id, record = is_rec(evil_pts, max(evil_pts)),
                meta = paste0(position, " \u00b7 ", team, " \u00b7 ", season, " Week ",
                              as.integer(week), " \u00b7 ", qtr_label(qtr))) %>%
      award_list()
  })
  
  # Best single games of each playoff round, since 1999
  ROUNDS <- c(wc = "Wild Card", div = "Divisional", conf = "Conference Championship", sb = "Super Bowl")
  for (id in names(ROUNDS)) {
    local({
      r <- ROUNDS[[id]]; oid <- paste0("round_", id)
      output[[oid]] <- renderUI({
        PLAYOFF_GAMES %>% filter(round == r) %>% top_games() %>%
          transmute(name = player_display_name, headshot = headshot_url, pts = evil_pts,
                    pid = player_id, record = is_rec(evil_pts, max(evil_pts)),
                    meta = paste0(position, " \u00b7 ", team, " \u00b7 ", season, " Week ", week)) %>%
          award_list()
      })
    })
  }
  
  output$hist_careers <- renderUI({
    if (is.null(HISTORY)) return(history_missing())
    if (is.null(HISTORY$careers_reg)) {
      return(div(class = "lb-empty", "Run build_careers.R once to add career totals."))
    }
    post <- isTRUE(input$include_post)
    past <- if (post) HISTORY$careers_all else HISTORY$careers_reg
    combine_careers(past, career_totals(scored, post = post)) %>%
      top_games() %>%
      transmute(name = player_display_name, headshot = headshot_url, pts = evil_pts,
                pid = player_id, record = is_rec(evil_pts, max(evil_pts)),
                meta = paste0(position, " \u00b7 ",
                              if_else(first_season == last_season, as.character(first_season),
                                      paste0(first_season, "\u2013", last_season)),
                              " \u00b7 ", games, " games")) %>%
      award_list()
  })
  
  # ---- All-Evil Team (First and Second Team, by season total) ----
  output$all_evil <- renderUI({
    b    <- allevil_data()
    team <- build_all_evil(reg_only(b$scored), reg_only(b$dst))
    if (identical(input$allevil_team, "second")) {
      all_evil_card("Second Team All-Evil", team$second, b$season)
    } else {
      all_evil_card("First Team All-Evil", team$first, b$season)
    }
  })
}

# Save any newly computed past-season results for the next start
if (.derived_dirty) write_cache(.derived, DERIVED_FILE)

shinyApp(ui, server)
