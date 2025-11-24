# 04_track_model_performance.R
# Summarize how the model performs on bets it actually recommends
# (bet_reco_side / bet_reco_total) using priced_* CSVs and hist_nhl_games.csv

suppressPackageStartupMessages({
  library(readr)
  library(dplyr)
  library(stringr)
  library(tibble)
  library(lubridate)
  library(purrr)
})

# ========= Helpers =========

american_to_units_win <- function(us) {
  # units won when risking 1 unit at American odds
  x <- suppressWarnings(as.numeric(us))
  ifelse(is.na(x), NA_real_,
         ifelse(x > 0, x / 100, 100 / (-x)))
}

parse_side_pick <- function(txt) {
  # Expects strings like "HOME EDM (edge 5.3%)" or "AWAY NYR (edge 3.1%)"
  if (is.na(txt) || !nzchar(txt)) {
    return(list(side = NA_character_, team_pick = NA_character_))
  }
  m <- str_match(txt, "^(HOME|AWAY)\\s+([A-Z]{2,3})")
  list(
    side = m[,2],
    team_pick = m[,3]
  )
}

parse_total_pick <- function(txt) {
  # Expects strings like "OVER 6.5 (edge 4.2%)" or "UNDER 5 (edge 3.0%)"
  if (is.na(txt) || !nzchar(txt)) {
    return(list(direction = NA_character_, line = NA_real_))
  }
  m <- str_match(txt, "^(OVER|UNDER)\\s+([0-9\\.]+)")
  list(
    direction = m[,2],
    line      = suppressWarnings(as.numeric(m[,3]))
  )
}

determine_total_outcome <- function(direction, line, home_goals, away_goals) {
  if (is.na(direction) || is.na(line) || is.na(home_goals) || is.na(away_goals)) {
    return("unknown")
  }
  tot <- home_goals + away_goals
  is_int_line <- abs(line - round(line)) < 1e-8
  
  if (direction == "OVER") {
    if (tot > line) return("win")
    if (tot < line) return("loss")
    if (is_int_line && tot == line) return("push")
    return("loss") # tie on half-goal line shouldn't happen, but be safe
  } else if (direction == "UNDER") {
    if (tot < line) return("win")
    if (tot > line) return("loss")
    if (is_int_line && tot == line) return("push")
    return("loss")
  } else {
    return("unknown")
  }
}

determine_side_outcome <- function(side, home_goals, away_goals) {
  if (is.na(side) || is.na(home_goals) || is.na(away_goals)) {
    return("unknown")
  }
  if (home_goals == away_goals) {
    # moneyline pushes on tie if OT/SO not modeled separately
    return("push")
  }
  if (side == "HOME") {
    if (home_goals > away_goals) "win" else "loss"
  } else if (side == "AWAY") {
    if (away_goals > home_goals) "win" else "loss"
  } else {
    "unknown"
  }
}

# ========= 1) Load history =========

if (!file.exists("hist_nhl_games.csv")) {
  stop("hist_nhl_games.csv not found in working directory.")
}

games_hist <- readr::read_csv("hist_nhl_games.csv", show_col_types = FALSE) %>%
  mutate(
    date = as.Date(date),
    home = toupper(trimws(home)),
    away = toupper(trimws(away))
  )

# ========= 2) Load all priced_* files =========

get_priced_files <- function() {
  if (!dir.exists("slates")) return(character(0))
  list.files("slates", pattern = "^priced_\\d{4}-\\d{2}-\\d{2}\\.csv$",
             full.names = TRUE, recursive = TRUE)
}

priced_files <- get_priced_files()
if (!length(priced_files)) {
  stop("No priced_* files found under slates/. Run your pricing pipeline first.")
}

read_priced <- function(path) {
  df <- readr::read_csv(path, show_col_types = FALSE)
  
  # Always take the date from the filename, ignore any date column inside the file
  m <- stringr::str_match(basename(path), "^priced_(\\d{4}-\\d{2}-\\d{2})\\.csv$")
  file_date <- if (!is.na(m[1,2])) as.Date(m[1,2]) else NA
  
  df %>%
    dplyr::mutate(
      date = file_date,
      home = toupper(trimws(home)),
      away = toupper(trimws(away))
    )
}

priced_all <- purrr::map_dfr(priced_files, read_priced)

# ========= 3) Extract side picks =========

side_picks_raw <- priced_all %>%
  filter(!is.na(bet_reco_side) & nzchar(bet_reco_side))

if (nrow(side_picks_raw) == 0) {
  message("No side picks found (bet_reco_side all NA).")
} 

side_picks <- side_picks_raw %>%
  rowwise() %>%
  mutate(
    parsed = list(parse_side_pick(bet_reco_side)),
    side   = parsed$side,
    team_pick = parsed$team_pick
  ) %>%
  ungroup() %>%
  select(-parsed)

# Sanity: side should be HOME or AWAY
side_picks <- side_picks %>%
  filter(side %in% c("HOME","AWAY"))

# Join to game results
side_picks_j <- side_picks %>%
  left_join(
    games_hist %>% select(date, home, away, home_goals, away_goals),
    by = c("date","home","away")
  ) %>%
  mutate(
    outcome = mapply(determine_side_outcome, side, home_goals, away_goals),
    odds    = ifelse(side == "HOME", home_market_us, away_market_us),
    units_win = american_to_units_win(odds),
    profit_units = case_when(
      outcome == "win"  ~ units_win,
      outcome == "loss" ~ -1,
      outcome == "push" ~ 0,
      TRUE              ~ NA_real_
    ),
    # model edge (true prob - implied) based on which side we took
    edge = case_when(
      side == "HOME" ~ p_home - home_implied,
      side == "AWAY" ~ p_away - away_implied,
      TRUE           ~ NA_real_
    )
  )

# ========= 4) Extract total picks =========

total_picks_raw <- priced_all %>%
  filter(!is.na(bet_reco_total) & nzchar(bet_reco_total))

total_picks <- total_picks_raw %>%
  rowwise() %>%
  mutate(
    parsed = list(parse_total_pick(bet_reco_total)),
    direction = parsed$direction,
    line      = parsed$line
  ) %>%
  ungroup() %>%
  select(-parsed)

total_picks <- total_picks %>%
  filter(direction %in% c("OVER","UNDER"))

total_picks_j <- total_picks %>%
  left_join(
    games_hist %>% select(date, home, away, home_goals, away_goals),
    by = c("date","home","away")
  ) %>%
  mutate(
    outcome = mapply(determine_total_outcome, direction, line, home_goals, away_goals),
    odds    = ifelse(direction == "OVER", over_market_us, under_market_us),
    units_win = american_to_units_win(odds),
    profit_units = case_when(
      outcome == "win"  ~ units_win,
      outcome == "loss" ~ -1,
      outcome == "push" ~ 0,
      TRUE              ~ NA_real_
    ),
    # model edge for totals
    edge = case_when(
      direction == "OVER"  ~ p_over  - over_implied,
      direction == "UNDER" ~ p_under - under_implied,
      TRUE                 ~ NA_real_
    )
  )

# ========= 5) Combine & summarize =========

side_res <- side_picks_j %>%
  mutate(type = "side") %>%
  select(type, date, home, away, bet_reco_side, odds, outcome, profit_units, edge)

tot_res <- total_picks_j %>%
  mutate(type = "total") %>%
  select(type, date, home, away, bet_reco_total, odds, outcome, profit_units, edge)

all_bets <- bind_rows(
  side_res %>% rename(bet_reco = bet_reco_side),
  tot_res  %>% rename(bet_reco = bet_reco_total)
)

if (!nrow(all_bets)) {
  stop("No recommended bets found across priced_* files.")
}

# Overall stats
overall_summary <- all_bets %>%
  filter(!is.na(profit_units)) %>%
  summarise(
    n_bets   = n(),
    n_wins   = sum(outcome == "win"),
    n_losses = sum(outcome == "loss"),
    n_pushes = sum(outcome == "push"),
    win_pct  = n_wins / pmax(1, n_wins + n_losses),
    roi      = sum(profit_units) / n_bets
  )

by_type_summary <- all_bets %>%
  filter(!is.na(profit_units)) %>%
  group_by(type) %>%
  summarise(
    n_bets   = n(),
    n_wins   = sum(outcome == "win"),
    n_losses = sum(outcome == "loss"),
    n_pushes = sum(outcome == "push"),
    win_pct  = n_wins / pmax(1, n_wins + n_losses),
    roi      = sum(profit_units) / n_bets,
    .groups = "drop"
  )

# Edge buckets
edge_bucket_summary <- all_bets %>%
  filter(!is.na(edge), !is.na(profit_units)) %>%
  mutate(
    edge_bucket = cut(
      edge,
      breaks = c(0, 0.03, 0.05, 0.07, Inf),
      labels = c("0–3%", "3–5%", "5–7%", "7%+"),
      right = FALSE
    )
  ) %>%
  group_by(type, edge_bucket) %>%
  summarise(
    n_bets   = n(),
    n_wins   = sum(outcome == "win"),
    n_losses = sum(outcome == "loss"),
    n_pushes = sum(outcome == "push"),
    win_pct  = n_wins / pmax(1, n_wins + n_losses),
    roi      = sum(profit_units) / n_bets,
    .groups  = "drop"
  ) %>%
  arrange(type, edge_bucket)

# ========= 6) Print results =========

cat("\n===== MODEL PERFORMANCE (ALL RECOMMENDED BETS) =====\n\n")
cat("Overall:\n")
print(overall_summary)

cat("\nBy type (sides vs totals):\n")
print(by_type_summary)

cat("\nBy edge bucket:\n")
print(edge_bucket_summary)

# Optionally, write detailed log for deeper analysis
readr::write_csv(all_bets, "model_bet_log.csv")
cat("\nWrote detailed bet log to model_bet_log.csv\n")