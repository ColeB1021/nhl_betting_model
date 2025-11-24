# results_tracker.R — unordered-key join + orientation-fix + scoring
suppressPackageStartupMessages({
  library(readr); library(dplyr); library(stringr); library(lubridate)
  library(tidyr); library(tibble); library(fs); library(janitor)
})

# ---------- Config: which date to score (REQUIRED) ----------
target_date_chr <- Sys.getenv("RESULTS_DATE", NA)
if (is.na(target_date_chr) || !nzchar(target_date_chr)) {
  stop("Set RESULTS_DATE=YYYY-MM-DD before running results_tracker.R")
}
target_date <- as.Date(target_date_chr)

# ---------- Paths ----------
year_dir    <- format(target_date, "%Y")
priced_path <- file.path("slates", year_dir, paste0("priced_", target_date, ".csv"))
if (!file_exists(priced_path)) {
  stop("Archived slate not found for ", target_date, ": ", priced_path,
       "\nRun 03_price_today.R for that date to create it.")
}

# ---------- Read archived model slate ----------
mod <- readr::read_csv(priced_path, show_col_types = FALSE) %>%
  clean_names() %>%
  mutate(
    date = as.Date(date),
    home = toupper(trimws(home)),
    away = toupper(trimws(away))
  )

# ---------- Choose results source ----------
results_path <- if (file_exists("results_latest.csv")) "results_latest.csv" else
  if (file_exists("nst_games_2025_26.csv")) "nst_games_2025_26.csv" else
    stop("No results source found (results_latest.csv or nst_games_2025_26.csv).")

# ---------- Read results (NST preferred; direct tricodes fallback) ----------
read_results_any <- function(path) {
  df <- readr::read_csv(path, show_col_types = FALSE, na = c("","-","NA"))
  names(df) <- tolower(names(df))
  
  # Prefer NST "Game" format
  if ("game" %in% names(df)) {
    game_norm <- df$game |>
      stringr::str_replace_all("[\u2013\u2014\u2212]", "-") |>  # normalize unicode dashes
      stringr::str_squish()
    
    m <- stringr::str_match(
      game_norm,
      "^(\\d{4}-\\d{2}-\\d{2})\\s*-\\s*(.*?)\\s+(\\d+)\\s*,\\s*(.*?)\\s+(\\d+)\\s*$"
    )
    
    # Cover both accented and unaccented, plus nicknames/typos
    fixups <- c(
      # exact full names (normalize to unaccented)
      "Montréal Canadiens" = "Montreal Canadiens",
      "St. Louis Blues"     = "St Louis Blues",
      
      # nicknames -> full names
      "Ducks"         = "Anaheim Ducks",
      "Coyotes"       = "Arizona Coyotes",
      "Bruins"        = "Boston Bruins",
      "Sabres"        = "Buffalo Sabres",
      "Flames"        = "Calgary Flames",
      "Hurricanes"    = "Carolina Hurricanes",
      "Blackhawks"    = "Chicago Blackhawks",
      "Avalanche"     = "Colorado Avalanche",
      "Blue Jackets"  = "Columbus Blue Jackets",
      "Stars"         = "Dallas Stars",
      "Red Wings"     = "Detroit Red Wings",
      "Oilers"        = "Edmonton Oilers",
      "Panthers"      = "Florida Panthers",
      "Kings"         = "Los Angeles Kings",
      "Wild"          = "Minnesota Wild",
      "Canadiens"     = "Montreal Canadiens",
      "Predators"     = "Nashville Predators",
      "Devils"        = "New Jersey Devils",
      "Islanders"     = "New York Islanders",
      "Rangers"       = "New York Rangers",
      "Senators"      = "Ottawa Senators",
      "Flyers"        = "Philadelphia Flyers",
      "Penguins"      = "Pittsburgh Penguins",
      "Sharks"        = "San Jose Sharks",
      "Kraken"        = "Seattle Kraken",
      "Blues"         = "St Louis Blues",
      "Lightning"     = "Tampa Bay Lightning",
      "Maple Leafs"   = "Toronto Maple Leafs",
      "Utah"          = "Utah Hockey Club",
      "Canucks"       = "Vancouver Canucks",
      "Golden Knights"= "Vegas Golden Knights",
      "Capitals"      = "Washington Capitals",
      "Jets"          = "Winnipeg Jets",
      
      # known typo inside NST “Game”
      "Lighting"      = "Lightning"
    )
    
    apply_fixups <- function(x) {
      x <- trimws(x)
      # If x is one of the keys, map to value; else return as-is
      ifelse(x %in% names(fixups), fixups[x], x)
    }
    
    # (keep your name2code as before)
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
    
    pg <- tibble::tibble(
      date       = as.Date(m[,2]),
      away_long  = apply_fixups(m[,3]),
      away_goals = suppressWarnings(as.integer(m[,4])),
      home_long  = apply_fixups(m[,5]),
      home_goals = suppressWarnings(as.integer(m[,6]))
    )
    
    out <- pg |>
      mutate(
        home = toupper(name2code[home_long]),
        away = toupper(name2code[away_long])
      ) |>
      filter(!is.na(date), !is.na(home), !is.na(away),
             !is.na(home_goals), !is.na(away_goals)) |>
      distinct(date, home, away, .keep_all = TRUE) |>
      select(date, home, away, home_goals, away_goals)
    
    return(out)
  }
  
  # Fallback: direct tricodes file
  req <- c("date","home","away","home_goals","away_goals")
  if (all(req %in% names(df))) {
    return(df |>
             mutate(date = as.Date(date),
                    home = toupper(trimws(home)),
                    away = toupper(trimws(away))) |>
             filter(!is.na(date)))
  }
  
  stop("Results file didn’t have 'Game' or direct (date/home/away/home_goals/away_goals).")
}

message("Reading results from: ", results_path)
res_all <- read_results_any(results_path)

# Filter to the target date _after_ parsing/mapping
res <- res_all |> dplyr::filter(date == !!target_date)

# If nothing matched the exact date, infer the correct results date from matchup keys
if (!nrow(res)) {
  message("No rows matched RESULTS_DATE=", target_date, 
          ". Inferring date from matchup keys…")
  
  # Build unordered keys: A_B regardless of home/away
  key_pair <- function(a, b) paste0(pmin(a, b), "_", pmax(a, b))
  
  model_pairs <- mod |>
    dplyr::transmute(model_pair = key_pair(home, away)) |>
    dplyr::distinct()
  
  res_pairs <- res_all |>
    dplyr::transmute(date, res_pair = key_pair(home, away))
  
  # Which date(s) in NST contain our model pairs?
  inferred <- res_pairs |>
    dplyr::inner_join(model_pairs, by = c("res_pair" = "model_pair")) |>
    dplyr::count(date, name = "n_pairs") |>
    dplyr::arrange(dplyr::desc(n_pairs))
  
  if (!nrow(inferred)) {
    stop("Could not infer a results date from NST. ",
         "Check the archived slate’s teams vs NST team mapping.")
  }
  
  # If one date clearly dominates, use it; otherwise print the table and use the top
  if (nrow(inferred) > 1) {
    message("Multiple candidate dates found in NST for these matchups:\n")
    print(inferred)
    message("Using the top date: ", inferred$date[1])
  }
  
  inferred_date <- inferred$date[1]
  res <- res_all |> dplyr::filter(date == inferred_date)
}

# ---------- Unordered-key join & orientation fix ----------
mk_key <- function(date, a, b) paste0(as.Date(date), "__", pmin(a,b), "_", pmax(a,b))

mod2 <- mod |> mutate(model_key = mk_key(date, home, away))
res2 <- res |> mutate(res_key = mk_key(date, home, away))

# Diagnostics if nothing matches the unordered key
if (!nrow(res2)) {
  stop("No results rows for ", target_date, " after parsing. ",
       "But your probe shows the date exists; double-check the archived slate’s date column.")
}

j <- mod2 |>
  left_join(
    res |> mutate(res_key = mk_key(date, home, away)) |>
      select(res_key, date_res = date, home_res = home, away_res = away,
             home_goals_res = home_goals, away_goals_res = away_goals),
    by = c("model_key" = "res_key")
  )

aligned <- j |>
  mutate(
    matched   = !is.na(date_res),
    need_swap = matched & (home == away_res & away == home_res),
    home_goals = ifelse(need_swap, away_goals_res, home_goals_res),
    away_goals = ifelse(need_swap, home_goals_res, away_goals_res)
  )

not_found <- aligned |> filter(!matched) |> select(date, home, away) |> arrange(date, home, away)

cat("\n==== DIAGNOSTICS for ", format(target_date), " ====\n\n", sep = "")
if (nrow(not_found)) {
  cat("In MODEL but not matched in RESULTS (first 10):\n")
  print(head(not_found, 10), n = 10)
} else {
  cat("All archived model games matched to results ✓\n")
}

joined <- aligned |> filter(matched)
if (!nrow(joined)) {
  stop("No matches for ", target_date, " after unordered-key join. ",
       "Check tricodes and that both sources use the same date.")
}

# ---------- Score ----------
scored <- joined |>
  mutate(
    home_win = as.integer(home_goals > away_goals),
    brier = (p_home - home_win)^2,
    logloss = {
      p <- pmin(pmax(p_home, 1e-12), 1 - 1e-12)
      -(home_win*log(p) + (1-home_win)*log1p(-p))
    }
  )

summary_row <- scored %>%
  summarise(
    date          = first(date),
    n_games       = n(),
    brier         = mean(brier),
    logloss       = mean(logloss),
    avg_p         = mean(p_home),
    home_win_rate = mean(home_win),
    avg_mu_total  = mean(mu_total, na.rm = TRUE),
    .groups = "drop"
  )

# ---------- Save daily & cumulative ----------
dir_daily <- file.path("results", year_dir)
dir_create(dir_daily, recurse = TRUE)
out_daily <- file.path(dir_daily, paste0("scored_", target_date, ".csv"))
readr::write_csv(scored, out_daily)

cum_path <- file.path("results", "scored_cumulative.csv")
if (file.exists(cum_path)) {
  old <- readr::read_csv(cum_path, show_col_types = FALSE)
  old <- old %>% filter(date != target_date) # prevent duplicates on re-run
  readr::write_csv(bind_rows(old, scored), cum_path)
} else {
  readr::write_csv(scored, cum_path)
}

message("✅ Scored ", nrow(scored), " games for ", target_date,
        "\n• Daily: ", out_daily,
        "\n• Cumulative: ", cum_path)
print(summary_row)
# (… continue with scoring exactly as you already have …)