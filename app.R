library(shiny)
library(tidyverse)
library(nflreadr)

SEASON <- 2026

source("scoring.R")   # POSITIONS, the scoring formula and play-by-play weights

# ---- Data ------------------------------------------------------------------

stats    <- load_player_stats(seasons = SEASON) %>% prep_stats()
schedule <- load_schedules(seasons = SEASON)
scored   <- score_games(stats, schedule)

# A regular-season week counts as finished only when every game in it is final,
# so Player of the Week isn't crowned after the Thursday game.
reg_weeks <- schedule %>%
  filter(game_type == "REG") %>%
  group_by(week) %>%
  summarise(done = all(!is.na(result)), .groups = "drop")
N_REG_WEEKS    <- max(reg_weeks$week)
complete_weeks <- reg_weeks$week[reg_weeks$done]

latest_week <- max(scored$week, na.rm = TRUE)

# ---- Player of the Week ----------------------------------------------------
# Highest single-game score in each finished regular-season week.
potw <- scored %>%
  filter(season_type == "REG", week %in% complete_weeks) %>%
  group_by(week) %>%
  slice_max(evil_pts, n = 1, with_ties = FALSE) %>%
  ungroup()

current_potw <- potw %>% slice_max(week, n = 1, with_ties = FALSE)

# ---- Plays and quarters (play-by-play) --------------------------------------

pbp            <- load_pbp_season(SEASON)
play_parts     <- score_plays(pbp, stats, SEASON)
play_scores    <- play_parts$plays
quarter_scores <- play_parts$quarters

# ---- Team Defense / Special Teams -------------------------------------------

TEAMS <- load_teams(current = TRUE) %>%
  transmute(team = team_abbr, team_name, team_nick, team_logo_espn,
            team_location = trimws(sub(paste0(" ", team_nick, "$"), "", team_name)))
TEAM_LOC  <- setNames(TEAMS$team_location, TEAMS$team)
TEAM_NICK <- setNames(TEAMS$team_nick,     TEAMS$team)

dst_scored <- score_dst(pbp, schedule) %>%
  left_join(TEAMS, by = "team") %>%
  mutate(player_display_name = coalesce(team_name, team),
         headshot_url = team_logo_espn)

# ---- History (1999 onward) ---------------------------------------------------
# Built once by build_history.R. The current season is added live on top, so a
# record-breaking performance this year shows up on the all-time boards.
HISTORY <- if (file.exists("history.rds")) readRDS("history.rds") else NULL

# ---- award_list helpers ---------------------------------------------------

POS_NAMES <- c(QB = "Quarterbacks", RB = "Running Backs", WR = "Wide Receivers",
               TE = "Tight Ends", K = "Kickers", P = "Punters",
               DST = "Defense / Special Teams")
POS_TABS   <- c(POSITIONS, "DST")                 # tabs on the Position Leaders page
POS_LABELS <- c(setNames(POSITIONS, POSITIONS), DST = "D/ST")

fmt_pts   <- function(x) formatC(x, format = "f", digits = 2)   # always 2 decimals (52.50, not 52.5)
qtr_label <- function(q) if_else(q >= 5, "OT", paste0("Q", q))

# "Michael Penix Jr." -> c("Michael", "Penix Jr.")
split_name <- function(name) {
  parts <- strsplit(name, " ", fixed = TRUE)[[1]]
  if (length(parts) <= 1) return(c("", name))
  c(parts[1], paste(parts[-1], collapse = " "))
}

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
lb_row <- function(rank, name, headshot, pts, meta,
                   first = NA, last = NA, logo = FALSE) {
  nm <- if (!is.na(last)) c(coalesce(first, ""), last) else split_name(name)
  div(
    class = "lb-row",
    div(class = "lb-rank", rank),
    div(
      class = "lb-body",
      div(class = "lb-score", fmt_pts(pts)),
      div(class = "lb-name",
          span(class = "lb-first", nm[1]),
          span(class = "lb-last",  nm[2]),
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
leaderboard <- function(df, start_rank = 1) {
  if (!nrow(df)) return(div(class = "lb-empty", "Nothing evil yet."))
  opt <- function(col, i, default) if (col %in% names(df)) df[[col]][i] else default
  div(class = "lb", lapply(seq_len(nrow(df)), function(i) {
    lb_row(start_rank + i - 1, df$name[i], df$headshot[i], df$pts[i], df$meta[i],
           first = opt("first", i, NA), last = opt("last", i, NA),
           logo = isTRUE(opt("logo", i, FALSE)))
  }))
}

award_card <- function(title, subtitle, output_id, note = NULL) {
  div(
    class = "award-card",
    div(
      class = "award-head",
      div(class = "brand-lockup brand-sm",
          span(class = "brand-year", SEASON),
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
potw_row <- function(wk) {
  winner <- potw[potw$week == wk, ]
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
  div(class = "potw-row",
      headshot_img(winner$headshot_url, winner$player_display_name, "potw-headshot", 80, 58),
      div(class = "potw-body",
          div(class = "lb-name",
              span(class = "lb-first", nm[1]),
              span(class = "lb-last", nm[2]),
              span(class = "lb-meta", paste0(winner$position, " \u00b7 ", winner$team,
                                             " \u00b7 ", fmt_pts(winner$evil_pts), " pts")))),
      week_box)
}

potw_page <- function() {
  half <- ceiling(N_REG_WEEKS / 2)
  div(class = "potw-wrap",
      div(class = "award-card potw-card",
          div(class = "award-head",
              div(class = "brand-lockup brand-sm",
                  span(class = "brand-year", SEASON),
                  span(class = "brand-text", "Evil Fantasy Football")),
              div(class = "award-name potw-title", "Player of the Week")),
          div(class = "potw-grid",
              div(class = "potw-col", lapply(seq_len(half), potw_row)),
              div(class = "potw-col", lapply((half + 1):N_REG_WEEKS, potw_row))),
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
            span(class = "potw-banner-name", w$player_display_name),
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
              p("Team Defense / Special Teams scoring has its own board under Position Leaders. ",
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
                tags$li(tags$b("Player of the Week"), " \u2013 the week's most evil single-game score.")
              ),
              p(class = "prose-kicker", "May the worst team win.")),
          social_links()))
}

# ---- UI --------------------------------------------------------------------

position_tab <- function(pos) {
  tabPanel(
    title = POS_LABELS[[pos]], value = pos,
    div(class = "award-grid",
        award_card(POS_NAMES[[pos]], "Top 5 Single Games",  paste0("single_", pos)),
        award_card(POS_NAMES[[pos]], "Top 5 Season Totals", paste0("total_", pos)))
  )
}

award_list <- function(df) {
  if (!nrow(df)) return(leaderboard(df))
  tagList(
    leaderboard(df[1, , drop = FALSE]),
    if (nrow(df) > 1) tags$details(
      class = "more",
      tags$summary(span(class = "when-closed", "Show 2–5"),
                   span(class = "when-open", "Hide 2–5")),
      leaderboard(df[-1, , drop = FALSE], start_rank = 2)))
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
      # Drop your helmet artwork at www/helmet.png and it will appear here
      if (file.exists("www/helmet.png")) img(class = "hero-helmet", src = "helmet.png", alt = ""),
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

  # Everyone, all positions combined
  tabPanel(
    "Award Race",
    div(class = "award-grid",
        award_card("Rex Grossman",  "Performance of the Year", "single_all"),
        award_card("Jon Kitna",     "Most Villainous Player",  "total_all"),
        award_card("Jalen Hurts",   "Play of the Year",        "play_all",
                   note = "Plays with a blocked punt are excluded."),
        award_card("Carson Palmer", "Hot Hand Award",          "quarter_all",
                   note = "Most evil points in a single quarter."),
        award_card("Goody Two-Shoes", "Least Evil Player",     "goody_all",
                   note = "Lowest season total. The least evil player in football."))
  ),

  # Weekly winners
  tabPanel("Player of the Week", potw_page()),

  # Broken out by position
  tabPanel(
    "Position Leaders",
    do.call(tabsetPanel, c(list(id = "pos_tabs", type = "pills"),
                           lapply(POS_TABS, position_tab)))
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
                   note = "Career evil points since 1999.")),
    div(class = "award-note history-note",
        paste0("Every season since 1999, including ", SEASON, " so far."))
  )
)

# ---- Server ----------------------------------------------------------------

server <- function(input, output, session) {

  reg_only <- function(df) {
    if (isTRUE(input$include_post)) df else filter(df, season_type == "REG")
  }
  filtered          <- reactive(reg_only(scored))
  filtered_plays    <- reactive(reg_only(play_scores))
  filtered_quarters <- reactive(reg_only(quarter_scores))
  filtered_dst      <- reactive(reg_only(dst_scored))

  # ---- Award Race ----
  output$single_all <- renderUI({
    top_games(filtered()) %>%
      transmute(name = player_display_name, headshot = headshot_url, pts = evil_pts,
                meta = paste0(position, " \u00b7 ", team, " \u00b7 Week ", week)) %>%
      award_list()
  })

  output$total_all <- renderUI({
    top_totals(filtered()) %>%
      transmute(name = player_display_name, headshot = headshot_url, pts = evil_pts,
                meta = paste0(position, " \u00b7 ", team, " \u00b7 ", games, " games")) %>%
      award_list()
  })

  output$play_all <- renderUI({
    top_games(filtered_plays()) %>%
      transmute(name = player_display_name, headshot = headshot_url, pts = evil_pts,
                meta = paste0(position, " \u00b7 ", team, " \u00b7 Week ", as.integer(week),
                              " \u00b7 ", qtr_label(qtr))) %>%
      award_list()
  })

  output$quarter_all <- renderUI({
    top_games(filtered_quarters()) %>%
      transmute(name = player_display_name, headshot = headshot_url, pts = evil_pts,
                meta = paste0(position, " \u00b7 ", team, " \u00b7 Week ", as.integer(week),
                              " \u00b7 ", qtr_label(qtr))) %>%
      award_list()
  })

  # ---- Goody Two-Shoes: lowest season total ----
  output$goody_all <- renderUI({
    top_totals(filtered(), lowest = TRUE) %>%
      transmute(name = player_display_name, headshot = headshot_url, pts = evil_pts,
                meta = paste0(position, " \u00b7 ", team, " \u00b7 ", games, " games")) %>%
      award_list()
  })

  # ---- History (all-time, 1999 onward + current season) ----
  HIST_COLS <- c("season", "week", "season_type", "qtr", "player_display_name",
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
                meta = paste0(position, " \u00b7 ", team, " \u00b7 ", season,
                              " \u00b7 ", games, " games")) %>%
      award_list()
  })

  output$hist_quarters <- renderUI({
    if (is.null(HISTORY)) return(history_missing())
    hist_board(HISTORY$quarters, quarter_scores) %>%
      transmute(name = player_display_name, headshot = headshot_url, pts = evil_pts,
                meta = paste0(position, " \u00b7 ", team, " \u00b7 ", season, " Week ",
                              as.integer(week), " \u00b7 ", qtr_label(qtr))) %>%
      award_list()
  })

  output$hist_plays <- renderUI({
    if (is.null(HISTORY)) return(history_missing())
    hist_board(HISTORY$plays, play_scores) %>%
      transmute(name = player_display_name, headshot = headshot_url, pts = evil_pts,
                meta = paste0(position, " \u00b7 ", team, " \u00b7 ", season, " Week ",
                              as.integer(week), " \u00b7 ", qtr_label(qtr))) %>%
      award_list()
  })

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
                meta = paste0(position, " \u00b7 ",
                              if_else(first_season == last_season, as.character(first_season),
                                      paste0(first_season, "\u2013", last_season)),
                              " \u00b7 ", games, " games")) %>%
      award_list()
  })

  # ---- D/ST (team logos instead of headshots) ----
  output$single_DST <- renderUI({
    top_games(filtered_dst()) %>%
      transmute(name = player_display_name, headshot = headshot_url, pts = evil_pts,
                first = TEAM_LOC[team], last = paste(coalesce(TEAM_NICK[team], team), "D/ST"),
                logo = TRUE, meta = paste0("vs ", opp, " \u00b7 Week ", week)) %>%
      award_list()
  })

  output$total_DST <- renderUI({
    top_totals(filtered_dst()) %>%
      transmute(name = player_display_name, headshot = headshot_url, pts = evil_pts,
                first = TEAM_LOC[team], last = paste(coalesce(TEAM_NICK[team], team), "D/ST"),
                logo = TRUE, meta = paste0(games, " games")) %>%
      award_list()
  })

  # ---- By position ----
  for (pos in POSITIONS) {
    local({
      p <- pos

      output[[paste0("single_", p)]] <- renderUI({
        filtered() %>%
          filter(position == p) %>%
          top_games() %>%
          transmute(name = player_display_name, headshot = headshot_url, pts = evil_pts,
                    meta = paste0(team, " \u00b7 Week ", week)) %>%
          award_list()
      })

      output[[paste0("total_", p)]] <- renderUI({
        filtered() %>%
          filter(position == p) %>%
          top_totals() %>%
          transmute(name = player_display_name, headshot = headshot_url, pts = evil_pts,
                    meta = paste0(team, " \u00b7 ", games, " games")) %>%
          award_list()
      })
    })
  }
}

shinyApp(ui, server)
