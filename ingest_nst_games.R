# ingest_nst_games.R
# Converts Natural Stat Trick per-team game logs (two rows per game) into one row per game.
# Inputs:
#   - nst_games_2023_25.csv
#   - nst_games_2025_26.csv (optional)
# Output:
#   - hist_nhl_games.csv

suppressPackageStartupMessages({
  library(readr); library(dplyr); library(stringr); library(lubridate); library(tibble)
})

`%||%` <- function(a,b) if (is.null(a)) b else a

# --- robust name fixups + mapping ---
fixups <- c(
  # normalize accents/punct handled in apply_fixups; these are semantic remaps:
  "Montréal Canadiens" = "Montreal Canadiens",
  "St. Louis Blues"    = "St Louis Blues",
  
  # nicknames/short forms -> full names (NST uses these a lot)
  "Ducks"="Anaheim Ducks","Coyotes"="Arizona Coyotes","Bruins"="Boston Bruins",
  "Sabres"="Buffalo Sabres","Flames"="Calgary Flames","Hurricanes"="Carolina Hurricanes",
  "Blackhawks"="Chicago Blackhawks","Avalanche"="Colorado Avalanche","Blue Jackets"="Columbus Blue Jackets",
  "Stars"="Dallas Stars","Red Wings"="Detroit Red Wings","Oilers"="Edmonton Oilers",
  "Panthers"="Florida Panthers","Kings"="Los Angeles Kings","Wild"="Minnesota Wild",
  "Canadiens"="Montreal Canadiens","Predators"="Nashville Predators","Devils"="New Jersey Devils",
  "Islanders"="New York Islanders","Rangers"="New York Rangers","Senators"="Ottawa Senators",
  "Flyers"="Philadelphia Flyers","Penguins"="Pittsburgh Penguins","Sharks"="San Jose Sharks",
  "Kraken"="Seattle Kraken","Canucks"="Vancouver Canucks","Golden Knights"="Vegas Golden Knights",
  "Capitals"="Washington Capitals","Jets"="Winnipeg Jets",
  "Lightning"="Tampa Bay Lightning","Lighting"="Tampa Bay Lightning",
  "Leafs"="Toronto Maple Leafs","Maple Leafs"="Toronto Maple Leafs",
  "Blues"="St Louis Blues",
  
  # Utah variants seen in feeds
  "Utah"    ="Utah Hockey Club",
  "Utah HC" ="Utah Hockey Club",
  "Mammoth" ="Utah Hockey Club"
)

apply_fixups <- function(x) {
  x <- trimws(x)
  # normalize common unicode oddities first
  x <- gsub("[\u2013\u2014\u2212]", "-", x)  # dashes → hyphen
  x <- gsub("\u00E9", "e", x, fixed = TRUE)  # é -> e
  x <- gsub("\\.", "", x)                    # drop dots ("St.")
  x <- gsub("\\s+", " ", x)                  # collapse multi-space
  ifelse(x %in% names(fixups), fixups[x], x)
}

name2code <- c(
  "Anaheim Ducks"="ANA","Arizona Coyotes"="ARI","Boston Bruins"="BOS","Buffalo Sabres"="BUF",
  "Calgary Flames"="CGY","Carolina Hurricanes"="CAR","Chicago Blackhawks"="CHI","Colorado Avalanche"="COL",
  "Columbus Blue Jackets"="CBJ","Dallas Stars"="DAL","Detroit Red Wings"="DET","Edmonton Oilers"="EDM",
  "Florida Panthers"="FLA","Los Angeles Kings"="LAK","Minnesota Wild"="MIN","Montreal Canadiens"="MTL",
  "Nashville Predators"="NSH","New Jersey Devils"="NJD","New York Islanders"="NYI","New York Rangers"="NYR",
  "Ottawa Senators"="OTT","Philadelphia Flyers"="PHI","Pittsburgh Penguins"="PIT","San Jose Sharks"="SJS",
  "Seattle Kraken"="SEA","St Louis Blues"="STL","Tampa Bay Lightning"="TBL","Toronto Maple Leafs"="TOR",
  "Utah Hockey Club"="UTA","Vancouver Canucks"="VAN","Vegas Golden Knights"="VGK","Washington Capitals"="WSH",
  "Winnipeg Jets"="WPG"
)

parse_game_string <- function(game_chr) {
  game_chr <- stringr::str_replace_all(game_chr, "[\u2013\u2014\u2212]", "-") |> stringr::str_squish()
  m <- stringr::str_match(game_chr, "^(\\d{4}-\\d{2}-\\d{2})\\s*-\\s*(.*?)\\s+(\\d+)\\s*,\\s*(.*?)\\s+(\\d+)\\s*$")
  tibble(
    date       = as.Date(m[,2]),
    away_long  = apply_fixups(m[,3]),
    away_goals = suppressWarnings(as.integer(m[,4])),
    home_long  = apply_fixups(m[,5]),
    home_goals = suppressWarnings(as.integer(m[,6]))
  )
}

norm_nst <- function(df) {
  names(df) <- tolower(names(df))
  stopifnot("game" %in% names(df))
  pg <- parse_game_string(df$game)
  tibble(
    date       = pg$date,
    away_long  = pg$away_long,
    home_long  = pg$home_long,
    away_goals = pg$away_goals,
    home_goals = pg$home_goals,
    team_full  = apply_fixups(as.character(df[["team"]] %||% df[["team_name"]] %||% df[["for"]] %||% NA)),
    opp_full   = apply_fixups(as.character(df[["opponent"]] %||% df[["opp"]] %||% NA)),
    xgf        = suppressWarnings(as.numeric(df[["xgf"]] %||% df[["xgfor"]])),
    xga        = suppressWarnings(as.numeric(df[["xga"]] %||% df[["xgagainst"]]))
  ) |>
    mutate(
      season_end_year = ifelse(lubridate::month(date) >= 10, lubridate::year(date) + 1, lubridate::year(date)),
      away_code = name2code[away_long],
      home_code = name2code[home_long],
      team_code = name2code[team_full],
      opp_code  = name2code[opp_full]
    )
}

pick_side_xg <- function(df, side = c("home","away")) {
  side <- match.arg(side)
  target_long <- if (side == "home") df$home_long[1] else df$away_long[1]
  target_code <- if (side == "home") df$home_code[1] else df$away_code[1]
  idx <- which(df$team_full == target_long)
  if (length(idx) == 0) idx <- which(df$team_code == target_code)
  if (length(idx) == 0) return(NA_real_)
  df$xgf[idx][1]
}

read_nst_file <- function(path) {
  if (!file.exists(path)) return(tibble())
  df <- read_csv(path, show_col_types = FALSE)
  norm_nst(df)
}

# -------- ingest + guard for unmapped BEFORE collapsing --------
hist_2325 <- read_nst_file("nst_games_2023_25.csv")
curr_2526 <- read_nst_file("nst_games_2025_26.csv")
nst_all   <- bind_rows(hist_2325, curr_2526)
if (nrow(nst_all) == 0) stop("No rows ingested. Check your CSVs and headers.")

# guard: list any long-names that didn't map to tricodes
bad <- bind_rows(
  nst_all %>% filter(is.na(home_code)) %>% distinct(side := "home",  name := home_long),
  nst_all %>% filter(is.na(away_code)) %>% distinct(side := "away",  name := away_long)
) %>% distinct()

if (nrow(bad) > 0) {
  message("⚠ Unmapped names detected (update fixups):")
  print(bad, n = 100)
  stop("Unmapped team names present. Fix and re-run.")
}

# -------- collapse to one row per game --------
nst_all <- nst_all %>% mutate(game_id = paste0(date, "__", pmin(away_code, home_code), "_", pmax(away_code, home_code)))

games <- nst_all %>%
  group_by(game_id) %>%
  group_modify(~{
    df <- .x
    tibble(
      date            = df$date[1],
      season_end_year = df$season_end_year[1],
      home            = df$home_code[1],
      away            = df$away_code[1],
      home_goals      = df$home_goals[1],
      away_goals      = df$away_goals[1],
      home_xg         = pick_side_xg(df, "home"),
      away_xg         = pick_side_xg(df, "away")
    )
  }) %>%
  ungroup() %>%
  arrange(date, home, away)

out <- games %>% select(date, season_end_year, home, away, home_goals, away_goals, home_xg, away_xg)
write_csv(out, "hist_nhl_games.csv")
cat("✅ Wrote hist_nhl_games.csv with", nrow(out), "games across",
    length(unique(out$season_end_year)), "season(s).\n")