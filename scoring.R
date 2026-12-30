# =============================================================================
# Evil Fantasy Football scoring
#
# Shared by app.R (current season) and build_history.R (1999 onward), so every
# page uses exactly the same math. If your league's scoring changes, change it
# here (score_games() for box scores, PLAY_W for play-by-play) and update the
# SCORING table in app.R that the How to Score page displays.
# =============================================================================

POSITIONS <- c("QB", "RB", "WR", "TE", "K", "P")

# Every stat used in the scoring formula. Any column missing from the
# nflreadr data for a given season gets created as 0 so the formula never errors.
STAT_COLS <- c(
  "attempts", "completions", "passing_yards", "passing_tds",
  "passing_2pt_conversions", "passing_interceptions", "sacks_suffered",
  "carries", "rushing_yards", "rushing_tds", "rushing_2pt_conversions",
  "targets", "receptions", "receiving_yards", "receiving_tds",
  "receiving_2pt_conversions", "fumbles_total", "fumbles_lost_total",
  "fg_missed", "fg_missed_0_19", "fg_missed_20_29", "fg_missed_30_39",
  "fg_missed_40_49", "fg_missed_50_59", "fg_missed_60_", "pat_missed",
  "special_teams_tds", "fumble_recovery_tds", "pt_blocked",
  # only used for the ESPN PPR score
  "fg_made_0_19", "fg_made_20_29", "fg_made_30_39", "fg_made_40_49",
  "fg_made_50_59", "fg_made_60_", "pat_made"
)

# The player stats and play-by-play use a franchise's current code in every season,
# but older schedules use the code from that year.
current_code <- function(team) {
  recode(team, STL = "LA", SD = "LAC", OAK = "LV")
}

# ---- Weekly box scores -------------------------------------------------------

# Fill in any columns the scoring needs that a season's data doesn't have.
prep_stats <- function(stats) {
  if (!"fumbles_total" %in% names(stats)) {
    fum_cols <- intersect(c("sack_fumbles", "rushing_fumbles", "receiving_fumbles"), names(stats))
    stats$fumbles_total <- if (length(fum_cols)) rowSums(stats[fum_cols], na.rm = TRUE) else 0
  }
  if (!"fumbles_lost_total" %in% names(stats)) {
    lost_cols <- intersect(c("sack_fumbles_lost", "rushing_fumbles_lost", "receiving_fumbles_lost"),
                           names(stats))
    stats$fumbles_lost_total <- if (length(lost_cols)) rowSums(stats[lost_cols], na.rm = TRUE) else 0
  }
  for (col in STAT_COLS) {
    if (!col %in% names(stats)) stats[[col]] <- 0
  }
  if (!"headshot_url" %in% names(stats)) stats$headshot_url <- NA_character_
  stats
}

# One row per player per game, with evil points. `schedule` is load_schedules().
score_games <- function(stats, schedule) {
  games <- schedule %>%
    select(game_id, home_team, result) %>%
    filter(!is.na(result)) %>%
    mutate(home_team = current_code(home_team))   # so `loss` is right for moved teams
  
  stats %>%
    inner_join(games, by = "game_id") %>%
    mutate(
      across(all_of(STAT_COLS), ~ replace_na(.x, 0)),
      loss = as.integer((team == home_team & result < 0) |
                          (team != home_team & result > 0)),
      # The formula in the same groups as the How to Score page (the Teams page
      # shows each one). Return TDs and the team-loss point count as Miscellaneous;
      # kicking and punting are Special Teams.
      pass_pts = (attempts - completions) - 0.04 * passing_yards - 4 * passing_tds -
        passing_2pt_conversions + 10 * passing_interceptions + 2 * sacks_suffered,
      rush_pts = carries - 0.25 * rushing_yards - 2 * rushing_tds - rushing_2pt_conversions,
      rec_pts  = 3 * targets - 3 * receptions - 0.05 * receiving_yards - 2 * receiving_tds -
        receiving_2pt_conversions,
      misc_pts = 5 * fumbles_total + 10 * fumbles_lost_total - 6 * special_teams_tds -
        6 * fumble_recovery_tds + loss,
      st_pts   = fg_missed + 10 * fg_missed_0_19 + 10 * fg_missed_20_29 +
        10 * fg_missed_30_39 + 10 * fg_missed_40_49 + 5 * fg_missed_50_59 +
        3 * fg_missed_60_ + 5 * pat_missed + 25 * pt_blocked,
      evil_pts = pass_pts + rush_pts + rec_pts + misc_pts + st_pts
    ) %>%
    add_ppr() %>%
    filter(position %in% POSITIONS)
}

# ---- ESPN PPR score (Strongest Soldier and Thanos Club) ----------------------
# The values in espn_ppr_scoring, plus -2 per fumble lost. Players get nothing for
# return TDs. Also adds `chances` (carries + targets), used to skip small samples.
add_ppr <- function(df) {
  df %>%
    mutate(
      ppr_pts = 0.04 * passing_yards + 4 * passing_tds - 2 * passing_interceptions +
        2 * passing_2pt_conversions +
        0.1 * rushing_yards + 6 * rushing_tds + 2 * rushing_2pt_conversions +
        0.1 * receiving_yards + receptions + 6 * receiving_tds + 2 * receiving_2pt_conversions +
        3 * (fg_made_0_19 + fg_made_20_29 + fg_made_30_39) + 4 * fg_made_40_49 +
        5 * fg_made_50_59 + 6 * fg_made_60_ + pat_made - fg_missed -
        2 * fumbles_lost_total,
      chances = carries + targets
    )
}

# Targets are almost entirely missing from the data in these seasons, so the evil
# scores of RBs, WRs and TEs are far too low to compare with PPR.
NO_TARGET_SEASONS <- 2003:2008

# ---- Play-by-play (plays and quarters) --------------------------------------
#
# Weekly box score stats can't be split by play or quarter, so those awards
# are built from play-by-play. These weights mirror the formula above, one
# event at a time.

PLAY_W <- c(
  inc = 1,  py = -0.04, ptd = -4, p2pc = -1, int = 10, sk = 2,       # passing
  ra = 1,   ry = -0.25, rtd = -2, p2pr = -1,                         # rushing
  ret = 3,  rec = -3,   rey = -0.05, retd = -2, p2pre = -1,          # receiving
  fum = 5,  fuml = 10,                                               # fumbles
  fgm = 1,  fgm0 = 10,  fgm40 = 10, fgm50 = 5, fgm60 = 3, patm = 5,  # kicking
  ptb = 25,                                                          # blocked punt (punter)
  prtd = -6, krtd = -6, blkkrtd = -6, ftd = -6, inttd = -6, frtd = -6  # return / recovery TDs
)

PBP_COLS <- c(
  "game_id", "play_id", "qtr", "week", "season_type", "play_type", "desc", "posteam",
  "two_point_attempt", "two_point_conv_result", "sack", "incomplete_pass", "complete_pass",
  "pass_touchdown", "rush_touchdown", "interception", "return_touchdown",
  "passer_player_id", "passer_player_name", "passing_yards",
  "rusher_player_id", "rusher_player_name", "rushing_yards",
  "receiver_player_id", "receiver_player_name", "receiving_yards",
  "field_goal_attempt", "field_goal_result", "kick_distance", "yardline_100",
  "kicker_player_id", "kicker_player_name", "extra_point_attempt", "extra_point_result",
  "punt_blocked", "punter_player_id", "punter_player_name", "punt_attempt", "kickoff_attempt",
  "fumble", "fumble_lost", "fumbled_1_team", "fumbled_1_player_id", "fumbled_1_player_name",
  "fumbled_2_team", "fumbled_2_player_id", "fumbled_2_player_name",
  "fumble_recovery_1_team", "fumble_recovery_2_team",
  "td_team", "td_player_id", "td_player_name",
  # team defense / special teams
  "defteam", "safety", "defensive_two_point_conv", "yards_gained"
)

# Download one season of play-by-play (only the columns the scoring needs).
load_pbp_season <- function(season) {
  readr::read_csv(
    sprintf("https://github.com/nflverse/nflverse-data/releases/download/pbp/play_by_play_%d.csv.gz", season),
    col_select = any_of(PBP_COLS), guess_max = 100000, show_col_types = FALSE
  )
}

# One season's schedule. When its download fails, load_schedules() returns an empty
# table instead of stopping, so in that case read the same file straight from nflverse.
load_schedule_season <- function(season) {
  s <- suppressWarnings(load_schedules(seasons = season))
  if (!nrow(s)) {
    s <- readr::read_csv(
      "https://github.com/nflverse/nflverse-data/releases/download/schedules/games.csv",
      guess_max = 100000, show_col_types = FALSE) %>%
      filter(season == .env$season)
  }
  if (!nrow(s)) stop("The ", season, " schedule didn't download. Restart R and try again.")
  s
}

# Every return / recovery touchdown, labelled by type (stat column).
# Used for both players and D/ST.
classify_return_tds <- function(valid) {
  valid %>%
    filter(return_touchdown == 1) %>%
    mutate(stat = case_when(
      kickoff_attempt == 1 ~ "krtd",
      punt_attempt == 1 & punt_blocked == 1 ~ "blkkrtd",
      punt_attempt == 1 ~ "prtd",
      field_goal_attempt == 1 | extra_point_attempt == 1 ~ "blkkrtd",
      interception == 1 ~ "inttd",
      fumble == 1 & td_team == posteam ~ "ftd",
      fumble == 1 ~ "frtd",
      TRUE ~ NA_character_)) %>%
    filter(!is.na(stat))
}

# One row per player per play per stat, with points attached.
play_events <- function(pbp) {
  valid <- pbp %>% filter(!is.na(play_type), play_type != "no_play")
  reg   <- valid %>% filter(is.na(two_point_attempt) | two_point_attempt == 0)
  twopt <- valid %>% filter(two_point_attempt == 1)
  
  ev <- function(df, id, name, team, stat, value = 1) {
    df %>%
      transmute(game_id, play_id, qtr, week, season_type,
                team = {{ team }}, player_id = {{ id }}, stat = stat, value = {{ value }}) %>%
      filter(!is.na(player_id), !is.na(value))
  }
  
  pass_plays <- reg %>% filter(play_type %in% c("pass", "qb_spike"))
  # an interception also counts as an incompletion (attempts - completions)
  inc  <- pass_plays %>% filter(incomplete_pass == 1 | interception == 1) %>% ev(passer_player_id, passer_player_name, posteam, "inc")
  py   <- pass_plays %>% filter(sack == 0 | is.na(sack)) %>% ev(passer_player_id, passer_player_name, posteam, "py", passing_yards)
  ptd  <- pass_plays %>% filter(pass_touchdown == 1) %>% ev(passer_player_id, passer_player_name, posteam, "ptd")
  int  <- pass_plays %>% filter(interception == 1)   %>% ev(passer_player_id, passer_player_name, posteam, "int")
  sk   <- pass_plays %>% filter(sack == 1)           %>% ev(passer_player_id, passer_player_name, posteam, "sk")
  p2pc <- twopt %>% filter(two_point_conv_result == "success", play_type == "pass") %>% ev(passer_player_id, passer_player_name, posteam, "p2pc")
  
  rush_plays <- reg %>% filter(play_type %in% c("run", "qb_kneel")) %>%
    mutate(rid = coalesce(rusher_player_id, passer_player_id), rname = coalesce(rusher_player_name, passer_player_name))
  ra   <- rush_plays %>% ev(rid, rname, posteam, "ra")
  ry   <- rush_plays %>% ev(rid, rname, posteam, "ry", rushing_yards)
  rtd  <- rush_plays %>% filter(rush_touchdown == 1) %>% ev(rid, rname, posteam, "rtd")
  p2pr <- twopt %>% filter(two_point_conv_result == "success", play_type == "run") %>% ev(rusher_player_id, rusher_player_name, posteam, "p2pr")
  
  tgt   <- pass_plays %>% filter(!is.na(receiver_player_id), sack == 0 | is.na(sack))
  ret   <- tgt %>% ev(receiver_player_id, receiver_player_name, posteam, "ret")
  rec   <- tgt %>% filter(complete_pass == 1)  %>% ev(receiver_player_id, receiver_player_name, posteam, "rec")
  rey   <- tgt %>% filter(complete_pass == 1)  %>% ev(receiver_player_id, receiver_player_name, posteam, "rey", receiving_yards)
  retd  <- tgt %>% filter(pass_touchdown == 1) %>% ev(receiver_player_id, receiver_player_name, posteam, "retd")
  p2pre <- twopt %>% filter(two_point_conv_result == "success", play_type == "pass") %>% ev(receiver_player_id, receiver_player_name, posteam, "p2pre")
  
  # missed FGs (blocked FGs count as misses); distance buckets stack on the flat miss
  fgm <- valid %>% filter(field_goal_attempt == 1, field_goal_result %in% c("missed", "blocked")) %>%
    mutate(dist = coalesce(kick_distance, yardline_100 + 17),
           bucket = case_when(dist < 40 ~ "fgm0", dist < 50 ~ "fgm40", dist < 60 ~ "fgm50", TRUE ~ "fgm60"))
  fgm_flat <- fgm %>% ev(kicker_player_id, kicker_player_name, posteam, "fgm")
  fgm_bkt  <- fgm %>% transmute(game_id, play_id, qtr, week, season_type, team = posteam,
                                player_id = kicker_player_id, stat = bucket, value = 1) %>%
    filter(!is.na(player_id))
  patm <- valid %>% filter(extra_point_attempt == 1, extra_point_result %in% c("failed", "blocked")) %>%
    ev(kicker_player_id, kicker_player_name, posteam, "patm")
  ptb  <- valid %>% filter(punt_blocked == 1) %>% ev(punter_player_id, punter_player_name, posteam, "ptb")
  
  # fumbles (up to two fumblers per play) and fumbles lost
  fum_long <- bind_rows(
    valid %>% filter(!is.na(fumbled_1_player_id)) %>%
      transmute(game_id, play_id, qtr, week, season_type, team = fumbled_1_team, player_id = fumbled_1_player_id,
                lost = (!is.na(fumble_recovery_1_team) & fumble_recovery_1_team != fumbled_1_team) |
                  (fumble_lost == 1 & is.na(fumbled_2_player_id))),
    valid %>% filter(!is.na(fumbled_2_player_id)) %>%
      transmute(game_id, play_id, qtr, week, season_type, team = fumbled_2_team, player_id = fumbled_2_player_id,
                lost = !is.na(fumble_recovery_2_team) & fumble_recovery_2_team != fumbled_2_team))
  fum  <- fum_long %>% mutate(stat = "fum", value = 1) %>% select(-lost)
  fuml <- fum_long %>% filter(lost) %>% mutate(stat = "fuml", value = 1) %>% select(-lost)
  
  # return TDs
  ret_td <- classify_return_tds(valid) %>%
    transmute(game_id, play_id, qtr, week, season_type, team = td_team,
              player_id = td_player_id, stat, value = 1) %>%
    filter(!is.na(player_id))
  
  bind_rows(inc, py, ptd, int, sk, p2pc, ra, ry, rtd, p2pr, ret, rec, rey, retd, p2pre,
            fgm_flat, fgm_bkt, patm, ptb, fum, fuml, ret_td) %>%
    mutate(points = value * unname(PLAY_W[stat]))
}

# Play and quarter scores for one season.
# Returns list(plays = ..., quarters = ...), one row per player per play / quarter.
score_plays <- function(pbp, stats, season) {
  # Names and positions come from the weekly stats so play-level rows use the
  # same display names and the same position filter as the rest of the app.
  player_lookup <- stats %>%
    filter(position %in% POSITIONS) %>%
    distinct(player_id, .keep_all = TRUE) %>%
    select(player_id, player_display_name, position, headshot_url)
  
  events <- play_events(pbp) %>%
    inner_join(player_lookup, by = "player_id")
  stopifnot(!anyNA(events$points))
  
  # Blocked punts are a flat 25 and swamp everything else, so plays containing
  # one are left out of the play awards. They still count for quarters.
  blocked_punt_plays <- pbp %>%
    filter(punt_blocked == 1) %>%
    distinct(game_id, play_id)
  
  plays <- events %>%
    group_by(game_id, play_id, player_id) %>%
    summarise(
      player_display_name = first(player_display_name), position = first(position),
      headshot_url = first(headshot_url),
      team = first(team), week = first(week), qtr = first(qtr),
      season_type = first(season_type), evil_pts = sum(points), .groups = "drop"
    ) %>%
    anti_join(blocked_punt_plays, by = c("game_id", "play_id")) %>%
    left_join(pbp %>% select(game_id, play_id, desc), by = c("game_id", "play_id")) %>%
    mutate(season = .env$season)
  
  quarters <- events %>%
    group_by(game_id, qtr, player_id) %>%
    summarise(
      player_display_name = first(player_display_name), position = first(position),
      headshot_url = first(headshot_url),
      team = first(team), week = first(week),
      season_type = first(season_type), evil_pts = sum(points), .groups = "drop"
    ) %>%
    mutate(season = .env$season)
  
  list(plays = plays, quarters = quarters)
}

# Season totals per player. post = TRUE includes playoff games.
season_totals <- function(scored, post = FALSE) {
  if (!post) scored <- filter(scored, season_type == "REG")
  scored %>%
    group_by(season, player_id, player_display_name, position) %>%
    summarise(team = last(team), headshot_url = last(headshot_url),
              games = n(), evil_pts = sum(evil_pts), .groups = "drop")
}

# Career totals per player (one row per player). post = TRUE includes playoffs.
career_totals <- function(scored, post = FALSE) {
  if (!post) scored <- filter(scored, season_type == "REG")
  scored %>%
    arrange(season, week) %>%
    group_by(player_id) %>%
    summarise(player_display_name = last(player_display_name),
              position     = last(position),
              team         = last(team),
              headshot_url = last(headshot_url[!is.na(headshot_url)]),
              games        = n(),
              first_season = min(season),
              last_season  = max(season),
              evil_pts     = sum(evil_pts),
              .groups = "drop")
}

# Combine career rows from different sources (e.g. history + current season).
combine_careers <- function(...) {
  bind_rows(...) %>%
    arrange(last_season) %>%
    group_by(player_id) %>%
    summarise(player_display_name = last(player_display_name),
              position     = last(position),
              team         = last(team),
              headshot_url = last(headshot_url[!is.na(headshot_url)]),
              games        = sum(games),
              first_season = min(first_season),
              last_season  = max(last_season),
              evil_pts     = sum(evil_pts),
              .groups = "drop")
}

# ---- Team Defense / Special Teams ------------------------------------------
# Ported from the team-scoring section of EvilFantasyFootballPbpScoring.qmd.

DST_W <- c(d_sk = -1, d_int = -2, d_fr = -2, d_blkk = -2, d_sf = -2,
           d_inttd = -6, d_frtd = -6, d_krtd = -6, d_prtd = -6, d_blkkrtd = -6,
           d_2ptret = -2, d_1psf = 1000)

# Points allowed: 0.25 per point plus a tier bonus
pa_points <- function(pa) {
  0.25 * pa + case_when(pa == 0 ~ -5, pa <= 6 ~ -4, pa <= 13 ~ -3, pa <= 17 ~ -1,
                        pa <= 27 ~ 0, pa <= 34 ~ 1, pa <= 45 ~ 3, TRUE ~ 5)
}
# Total yards allowed tiers
ya_points <- function(ya) {
  case_when(ya < 100 ~ -5, ya < 200 ~ -3, ya < 300 ~ -2, ya < 350 ~ 0, ya < 400 ~ 1,
            ya < 450 ~ 3, ya < 500 ~ 5, ya < 550 ~ 6, TRUE ~ 7)
}

# One row per team per game, with evil points (position "DST").
score_dst <- function(pbp, schedule) {
  valid <- pbp %>% filter(!is.na(play_type), play_type != "no_play")
  reg   <- valid %>% filter(is.na(two_point_attempt) | two_point_attempt == 0)
  
  games <- schedule %>%
    filter(!is.na(result)) %>%
    mutate(season_type = if_else(game_type == "REG", "REG", "POST"))
  team_games <- bind_rows(
    games %>% transmute(game_id, season, week, season_type, team = home_team, opp = away_team,
                        pf = home_score, pa = away_score),
    games %>% transmute(game_id, season, week, season_type, team = away_team, opp = home_team,
                        pf = away_score, pa = home_score)) %>%
    # Matched to the play-by-play on current codes; `team` and `opp` keep the old ones
    mutate(team_now = current_code(team), opp_now = current_code(opp))
  
  tev <- function(df, team, stat) {
    df %>% transmute(game_id, team = {{ team }}, stat = stat) %>% filter(!is.na(team))
  }
  ret_td <- classify_return_tds(valid) %>% filter(stat != "ftd")   # FTD is an offense stat
  
  events <- bind_rows(
    reg %>% filter(sack == 1)         %>% tev(defteam, "d_sk"),
    reg %>% filter(interception == 1) %>% tev(defteam, "d_int"),
    valid %>% filter(!is.na(fumble_recovery_1_team), !is.na(fumbled_1_team),
                     fumble_recovery_1_team != fumbled_1_team) %>% tev(fumble_recovery_1_team, "d_fr"),
    valid %>% filter(!is.na(fumble_recovery_2_team), !is.na(fumbled_2_team),
                     fumble_recovery_2_team != fumbled_2_team) %>% tev(fumble_recovery_2_team, "d_fr"),
    ret_td %>% transmute(game_id, team = td_team, stat = paste0("d_", stat)) %>% filter(!is.na(team)),
    valid %>% filter(punt_blocked == 1 | field_goal_result %in% "blocked" |
                       extra_point_result %in% "blocked") %>% tev(defteam, "d_blkk"),
    pbp %>% filter(safety == 1) %>% tev(defteam, "d_sf"),   # includes safeties on penalties
    valid %>% filter(extra_point_result %in% "safety" | two_point_conv_result %in% "safety") %>%
      tev(defteam, "d_1psf"),
    valid %>% filter(defensive_two_point_conv == 1) %>% tev(defteam, "d_2ptret")
  ) %>%
    count(game_id, team_now = current_code(team), stat) %>%
    pivot_wider(names_from = stat, values_from = n, values_fill = 0)
  
  # Yards the opponent's offense gained
  off_yards <- reg %>%
    filter(play_type %in% c("pass", "run", "qb_kneel", "qb_spike")) %>%
    group_by(game_id, opp_now = current_code(posteam)) %>%
    summarise(ya = sum(yards_gained, na.rm = TRUE), .groups = "drop")
  
  out <- team_games %>%
    left_join(events, by = c("game_id", "team_now")) %>%
    left_join(off_yards, by = c("game_id", "opp_now")) %>%
    select(-team_now, -opp_now)
  for (s in names(DST_W)) {
    if (!s %in% names(out)) out[[s]] <- 0
    out[[s]] <- replace_na(out[[s]], 0)
  }
  out %>%
    mutate(
      ya   = replace_na(ya, 0),
      loss = as.integer(pf < pa),   # ties are not losses
      evil_pts = as.numeric(as.matrix(out[names(DST_W)]) %*% DST_W) +
        pa_points(pa) + ya_points(ya) + loss,
      player_id = team, position = "DST"
    )
}
