# ---- deps ----
library(hockeyR)
library(dplyr)
library(purrr)
library(tidyr)
library(lubridate)
library(stringr)
`%||%` <- function(a,b) if (is.null(a) || length(a)==0) b else a

# ---- helpers ----

# Safe wrapper: try load_pbp(); if not, fall back to scrape_game()
get_pbp_safe <- function(game_id) {
  out <- tryCatch(hockeyR::load_pbp(game_id = game_id), error = function(e) NULL)
  if (is.null(out)) {
    out <- tryCatch(hockeyR::scrape_game(game_id = game_id), error = function(e) NULL)
  }
  out
}

# Compute xG for shots if not already present
compute_xg_if_needed <- function(pbp) {
  if (is.null(pbp) || !nrow(pbp)) return(NULL)
  # If an xG column already exists (some builds), standardize and return
  if ("xG" %in% names(pbp)) return(pbp)
  if ("xg" %in% names(pbp)) { pbp$xG <- pbp$xg; return(pbp) }
  # Otherwise compute using hockeyR::calculate_xg()
  # calculate_xg() expects shot-like events w/ coords & context
  tryCatch({
    hockeyR::calculate_xg(pbp)
  }, error = function(e) {
    # If xG calc fails, return pbp without xG; we'll aggregate shots/goals only
    pbp
  })
}

# Aggregate one game's PBP to team-level stats
aggregate_game_team_stats <- function(game_id) {
  pbp <- get_pbp_safe(game_id)
  if (is.null(pbp) || !nrow(pbp)) return(NULL)
  
  # Normalize some common column names used by hockeyR builds
  # Typical: 'event_type', 'team', 'period', 'x', 'y', 'is_goal', 'shot_type'
  nm <- names(pbp)
  if (!"event_type" %in% nm && "event" %in% nm) names(pbp)[match("event", nm)] <- "event_type"
  if (!"team" %in% nm && "event_owner" %in% nm) names(pbp)[match("event_owner", nm)] <- "team"
  if (!"is_goal" %in% nm && "goal" %in% nm) names(pbp)[match("goal", nm)] <- "is_goal"
  
  pbp <- compute_xg_if_needed(pbp)
  
  # Keep shot events; hockeyR typically codes shots as SHOT/MISS/GOAL (BLOCK often excluded for xG)
  shot_like <- pbp %>%
    filter(toupper(event_type) %in% c("SHOT","GOAL","MISS"))
  
  # Some builds use 'xG' field name; ensure it's present (or NA)
  if (!"xG" %in% names(shot_like)) shot_like$xG <- NA_real_
  
  # Build team -> per-game aggregates
  team_agg <- shot_like %>%
    mutate(
      shots_on_goal = as.integer(toupper(event_type) %in% c("SHOT","GOAL")),
      is_goal = as.integer(toupper(event_type) == "GOAL")
    ) %>%
    group_by(team) %>%
    summarise(
      shots   = sum(shots_on_goal, na.rm = TRUE),
      goals   = sum(is_goal, na.rm = TRUE),
      xg      = sum(xG, na.rm = TRUE),
      .groups = "drop"
    )
  
  # Get home/away and date
  gi <- tryCatch(hockeyR::get_game_info(game_id), error = function(e) NULL)
  if (is.null(gi)) {
    # Best-effort fallback: try headers in pbp
    game_date <- suppressWarnings(as.Date(pbp$game_date[1] %||% pbp$date_time[1] %||% pbp$datetime[1]))
    home_team <- unique(pbp$home_team) %||% NA_character_
    away_team <- unique(pbp$away_team) %||% NA_character_
  } else {
    game_date <- suppressWarnings(as.Date(gi$game_date %||% gi$datetime %||% gi$date))
    home_team <- gi$home_team
    away_team <- gi$away_team
  }
  
  # Join team aggregates to home/away
  row <- tibble(
    game_id = game_id,
    date = game_date,
    home_team = home_team,
    away_team = away_team
  ) %>%
    left_join(team_agg %>% rename(home_team = team,
                                  home_shots = shots,
                                  home_goals = goals,
                                  home_xg    = xg),
              by = "home_team") %>%
    left_join(team_agg %>% rename(away_team = team,
                                  away_shots = shots,
                                  away_goals = goals,
                                  away_xg    = xg),
              by = "away_team") %>%
    mutate(
      goal_margin = home_goals - away_goals,
      shot_margin = home_shots - away_shots,
      xg_margin   = home_xg    - away_xg
    )
  
  row
}

# Pull & aggregate a whole season by end-year (e.g., 2025 for 2024-25)
build_season_games <- function(season_end_year, max_games = Inf) {
  ids <- tryCatch(hockeyR::get_game_ids(season = season_end_year), error = function(e) NULL)
  if (is.null(ids) || !nrow(ids)) stop("No game IDs for season ", season_end_year)
  # expect a column named 'game_id' (common); if not, find a likely ID column
  id_col <- if ("game_id" %in% names(ids)) "game_id" else names(ids)[1]
  game_ids <- ids[[id_col]]
  
  if (!is.infinite(max_games)) game_ids <- head(game_ids, max_games)
  
  # Map with safety (skip broken games but keep going)
  res <- map(game_ids, ~tryCatch(aggregate_game_team_stats(.x), error = function(e) NULL))
  out <- bind_rows(res)
  # Clean
  out %>%
    filter(!is.na(date), !is.na(home_team), !is.na(away_team)) %>%
    arrange(date, home_team, away_team)
}

# ---- USAGE ----
# Example: build last season and this season
games_2024_25 <- build_season_games(2025)  # 2024-25 season (end year 2025)
games_2025_26 <- build_season_games(2026)  # 2025-26 season (end year 2026)

games_all <- bind_rows(games_2024_25, games_2025_26)

nrow(games_2024_25); nrow(games_2025_26); nrow(games_all)
glimpse(games_all)

saveRDS(games_2024_25, "games_2024_25.rds")
saveRDS(games_2025_26, "games_2025_26.rds")