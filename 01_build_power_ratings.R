# 01_build_power_ratings.R — history-first, season tables blended if valid, never-flat power
suppressPackageStartupMessages({
  library(readr); library(dplyr); library(stringr); library(tibble); library(lubridate); library(tidyr)
})

# =================== Tunables ===================
# history vs season blend
SEASON_BLEND_WT <- 0.50   # weight for valid season-table signal (0..1). Set 0.0 to disable.
HIST_BLEND_WT   <- 1.00   # weight for history-based signal (primary)

# within-season recency for season tables
HALF_LIFE_GAMES <- 15

# rolling form from history (last-N)
FORM_N_SHORT <- 10
FORM_N_LONG  <- 25
FORM_ALPHA_ATK_SHORT <- 0.15
FORM_ALPHA_ATK_LONG  <- 0.05
FORM_ALPHA_DEF_SHORT <- 0.15
FORM_ALPHA_DEF_LONG  <- 0.05
B2B_ALPHA <- 0.05

# special-teams weights
ST_ALPHA_POWER <- 0.15
ST_ALPHA_ATK   <- 0.10
ST_ALPHA_DEF   <- 0.10

# final scaling guard
MIN_FINAL_SD <- 1e-6

# ============ helpers ============
zscore <- function(x) {
  s <- sd(x, na.rm = TRUE); m <- mean(x, na.rm = TRUE)
  if (is.finite(s) && s > 0) (x - m) / s else rep(0, length(x))
}
safe_rate <- function(n, d) ifelse(is.na(d) | d == 0, NA_real_, n / d)

# Fullname → tricode (for MoneyPuck)
name2code <- c(
  "Anaheim Ducks"="ANA","Arizona Coyotes"="ARI","Boston Bruins"="BOS","Buffalo Sabres"="BUF",
  "Calgary Flames"="CGY","Carolina Hurricanes"="CAR","Chicago Blackhawks"="CHI","Colorado Avalanche"="COL",
  "Columbus Blue Jackets"="CBJ","Dallas Stars"="DAL","Detroit Red Wings"="DET","Edmonton Oilers"="EDM",
  "Florida Panthers"="FLA","Los Angeles Kings"="LAK","Minnesota Wild"="MIN","Montréal Canadiens"="MTL",
  "Montreal Canadiens"="MTL","Nashville Predators"="NSH","New Jersey Devils"="NJD","New York Islanders"="NYI",
  "New York Rangers"="NYR","Ottawa Senators"="OTT","Philadelphia Flyers"="PHI","Pittsburgh Penguins"="PIT",
  "San Jose Sharks"="SJS","Seattle Kraken"="SEA","St Louis Blues"="STL","St. Louis Blues"="STL",
  "Tampa Bay Lightning"="TBL","Toronto Maple Leafs"="TOR","Utah Hockey Club"="UTA","Vancouver Canucks"="VAN",
  "Vegas Golden Knights"="VGK","Washington Capitals"="WSH","Winnipeg Jets"="WPG"
)

to_tricode <- function(v) {
  v <- toupper(trimws(v))
  is_code <- grepl("^[A-Z]{2,3}$", v)
  ifelse(is_code, v, name2code[v])
}

# ============ 1) PRIMARY: build from history ============
if (!file.exists("hist_nhl_games.csv")) {
  stop("hist_nhl_games.csv not found. Run your ingest first.")
}

hg <- readr::read_csv("hist_nhl_games.csv", show_col_types = FALSE) %>%
  mutate(
    home = toupper(trimws(home)),
    away = toupper(trimws(away))
  )

hg$home[hg$home == "ARI"] <- "UTA"
hg$away[hg$away == "ARI"] <- "UTA"
# Calibration-only alias happened elsewhere; ratings should reflect *current* league.
# If your history contains ARI legacy games and you want to attribute that talent to UTA
# for the 2025-26 season, you can uncomment the following two lines:
# hg$home <- ifelse(hg$home == "ARI", "UTA", hg$home)
# hg$away <- ifelse(hg$away == "ARI", "UTA", hg$away)

have_xg <- all(c("home_xg","away_xg") %in% names(hg))

# Long team-game frame from history
t_long <- bind_rows(
  hg %>% transmute(team = home, xg_for = if (have_xg) home_xg else NA_real_, xg_against = if (have_xg) away_xg else NA_real_, gf = home_goals, ga = away_goals),
  hg %>% transmute(team = away, xg_for = if (have_xg) away_xg else NA_real_, xg_against = if (have_xg) home_xg else NA_real_, gf = away_goals, ga = home_goals)
)

hist_team <- t_long %>%
  group_by(team) %>%
  summarise(
    xg_for_g      = mean(xg_for,      na.rm = TRUE),
    xg_against_g  = mean(xg_against,  na.rm = TRUE),
    gf_g          = mean(gf,          na.rm = TRUE),
    ga_g          = mean(ga,          na.rm = TRUE),
    .groups = "drop"
  )

# robust: if xG is mostly NA or flat, lean more on goals
xgd_g <- hist_team$xg_for_g - hist_team$xg_against_g
gd_g  <- hist_team$gf_g     - hist_team$ga_g

has_xg_signal <- is.finite(sd(xgd_g, na.rm = TRUE)) && sd(xgd_g, na.rm = TRUE) > MIN_FINAL_SD
w_xg <- if (has_xg_signal) 0.6 else 0.0
w_g  <- 1.0 - w_xg

# attack/defense composites from history
hist_team <- hist_team %>%
  mutate(
    atk_hist_raw = w_xg * xg_for_g + w_g * gf_g,
    def_hist_raw = w_xg * (-xg_against_g) + w_g * (-ga_g),
    attack_hist  = zscore(atk_hist_raw),
    defense_hist = zscore(def_hist_raw),
    power_hist   = 0.55 * attack_hist + 0.45 * defense_hist
  )

hist_sd <- sd(hist_team$power_hist, na.rm = TRUE)
if (!is.finite(hist_sd) || hist_sd <= MIN_FINAL_SD) {
  stop("History-built power has ~no spread. Inspect hist_nhl_games.csv contents.")
}

# ============ 2) OPTIONAL: season tables (MoneyPuck) ============
season_signal <- NULL
if (file.exists("2025_2026_team_situations.csv") && file.exists("teams (2).csv")) {
  teams_2025_26 <- read_csv("2025_2026_team_situations.csv", show_col_types = FALSE)
  teams_2024_25 <- read_csv("teams (2).csv",               show_col_types = FALSE)
  
  # Be permissive with column names
  # We need: team name, season (end year), situation, icetime (seconds), xGF, xGA, GF, GA, shots for/against, games_played (if present)
  norm_cols <- function(df) { names(df) <- tolower(names(df)); df }
  t26 <- norm_cols(teams_2025_26)
  t25 <- norm_cols(teams_2024_25)
  
  # pick columns
  pick <- function(df, nm_opts) {
    nm <- names(df)
    for (opt in nm_opts) {
      hit <- which(nm == tolower(opt))
      if (length(hit)) return(nm[hit[1]])
    }
    for (opt in nm_opts) {
      hit <- which(startsWith(nm, tolower(opt)))
      if (length(hit)) return(nm[hit[1]])
    }
    NA_character_
  }
  
  # Resolve columns (allowing MoneyPuck quirks)
  resolve <- function(df) {
    team_col <- pick(df, c("team","team...1","team...4","name","team_name"))
    season_col <- pick(df, c("season"))
    sit_col <- pick(df, c("situation","state"))
    icetime_col <- pick(df, c("icetime","timeonice","toi","time_on_ice"))
    xgf_col <- pick(df, c("xgoalsfor","xgf","expectedgoalsfor"))
    xga_col <- pick(df, c("xgoalsagainst","xga","expectedgoalsagainst"))
    gf_col  <- pick(df, c("goalsfor","gf"))
    ga_col  <- pick(df, c("goalsagainst","ga"))
    sogf_col <- pick(df, c("shotsongoalfor","shotsfor","sf"))
    soga_col <- pick(df, c("shotsongoalagainst","shotsagainst","sa"))
    gp_col   <- pick(df, c("games_played","gp"))
    
    tibble(
      team = df[[team_col]],
      season = suppressWarnings(as.integer(df[[season_col]])),
      situation = df[[sit_col]],
      icetime = suppressWarnings(as.numeric(df[[icetime_col]])),
      xgf = suppressWarnings(as.numeric(df[[xgf_col]])),
      xga = suppressWarnings(as.numeric(df[[xga_col]])),
      gf  = suppressWarnings(as.numeric(df[[gf_col]])),
      ga  = suppressWarnings(as.numeric(df[[ga_col]])),
      sf  = suppressWarnings(as.numeric(if (!is.na(sogf_col)) df[[sogf_col]] else NA_real_)),
      sa  = suppressWarnings(as.numeric(if (!is.na(soga_col)) df[[soga_col]] else NA_real_)),
      gp  = suppressWarnings(as.numeric(if (!is.na(gp_col))   df[[gp_col]]  else NA_real_))
    )
  }
  
  r26 <- resolve(t26)
  r25 <- resolve(t25)
  
  season_all <- bind_rows(
    r25 %>% mutate(src_season = "2024_25"),
    r26 %>% mutate(src_season = "2025_26")
  ) %>%
    mutate(
      team_full = as.character(team),
      team = to_tricode(team),
      situation = tolower(trimws(situation))
    ) %>%
    filter(!is.na(team), is.finite(icetime), icetime > 0, situation %in% c("all","5on5","5v5","ev","even","other"))
  
  # recency within season if games_played present; else equal weights
  lambda <- log(2) / HALF_LIFE_GAMES
  season_all <- season_all %>%
    group_by(team, season) %>%
    mutate(gp = ifelse(is.finite(gp), gp, max(row_number(), na.rm = TRUE)),
           recency_w = exp(lambda * (gp - max(gp, na.rm = TRUE)))) %>%
    ungroup()
  
  # per-60
  season_all <- season_all %>%
    mutate(
      xGF60 = 60 * safe_rate(xgf, icetime),
      xGA60 = 60 * safe_rate(xga, icetime),
      GF60  = 60 * safe_rate(gf,  icetime),
      GA60  = 60 * safe_rate(ga,  icetime)
    )
  
  # collapse to "all" situation per season with recency weighting
  season_avgs <- season_all %>%
    filter(situation %in% c("all","even","ev")) %>%
    group_by(team, season) %>%
    summarise(
      xGF60 = weighted.mean(xGF60, w = recency_w, na.rm = TRUE),
      xGA60 = weighted.mean(xGA60, w = recency_w, na.rm = TRUE),
      GF60  = weighted.mean(GF60,  w = recency_w, na.rm = TRUE),
      GA60  = weighted.mean(GA60,  w = recency_w, na.rm = TRUE),
      .groups = "drop"
    )
  
  # blend across seasons: double weight most recent
  most_recent <- max(season_avgs$season, na.rm = TRUE)
  season_blend <- season_avgs %>%
    group_by(team) %>%
    summarise(
      xGF60 = weighted.mean(xGF60, w = ifelse(season == most_recent, 2, 1), na.rm = TRUE),
      xGA60 = weighted.mean(xGA60, w = ifelse(season == most_recent, 2, 1), na.rm = TRUE),
      GF60  = weighted.mean(GF60,  w = ifelse(season == most_recent, 2, 1), na.rm = TRUE),
      GA60  = weighted.mean(GA60,  w = ifelse(season == most_recent, 2, 1), na.rm = TRUE),
      .groups = "drop"
    ) %>%
    mutate(
      atk_season_raw = 0.6 * xGF60 + 0.4 * GF60,
      def_season_raw = 0.6 * (-xGA60) + 0.4 * (-GA60),
      attack_season  = zscore(atk_season_raw),
      defense_season = zscore(def_season_raw),
      power_season   = 0.55 * attack_season + 0.45 * defense_season
    )
  
  sd_season <- sd(season_blend$power_season, na.rm = TRUE)
  
  if (is.finite(sd_season) && sd_season > MIN_FINAL_SD) {
    season_signal <- season_blend %>%
      dplyr::select(team, attack_season, defense_season, power_season)
  } else {
    message("⚠ Season-table signal has ~no spread → ignored in blend.")
    season_signal <- NULL
  }
  
  if (!is.null(season_signal)) {
    season_signal <- season_signal %>%
      dplyr::mutate(team = ifelse(team == "ARI", "UTA", team)) %>%
      dplyr::group_by(team) %>%
      dplyr::summarise(
        attack_season  = mean(attack_season,  na.rm = TRUE),
        defense_season = mean(defense_season, na.rm = TRUE),
        power_season   = mean(power_season,   na.rm = TRUE),
        .groups = "drop"
      )
  }
}

# ============ 3) Combine signals ============
ratings <- hist_team %>% select(team, attack_hist, defense_hist, power_hist)

if (!is.null(season_signal) && SEASON_BLEND_WT > 0) {
  ratings <- ratings %>%
    full_join(season_signal, by = "team") %>%
    mutate(
      attack = zscore(HIST_BLEND_WT * attack_hist + SEASON_BLEND_WT * coalesce(attack_season, 0)),
      defense= zscore(HIST_BLEND_WT * defense_hist + SEASON_BLEND_WT * coalesce(defense_season, 0)),
      power  = 0.55 * attack + 0.45 * defense
    ) %>%
    select(team, attack, defense, power)
} else {
  ratings <- ratings %>%
    transmute(team, attack = attack_hist, defense = defense_hist, power = power_hist)
}

# ============ 4) Rolling form (history) ============
form_features <- NULL
if (file.exists("hist_nhl_games.csv")) {
  hg2 <- readr::read_csv("hist_nhl_games.csv", show_col_types = FALSE) %>%
    mutate(date = as.Date(date)) %>%
    filter(!is.na(date), !is.na(home), !is.na(away))
  
  home_rows <- hg2 %>% transmute(team = toupper(home), date, xg_for = home_xg, xg_against = away_xg)
  away_rows <- hg2 %>% transmute(team = toupper(away), date, xg_for = away_xg, xg_against = home_xg)
  tg <- bind_rows(home_rows, away_rows) %>% arrange(team, date)
  
  tg <- tg %>%
    group_by(team) %>%
    mutate(rest_days = as.integer(date - lag(date)), b2b = as.integer(rest_days == 1)) %>%
    ungroup()
  
  lastN_mean <- function(x, n) { if (length(x) == 0) return(NA_real_); mean(tail(x, n), na.rm = TRUE) }
  
  form_short <- tg %>% group_by(team) %>% summarise(
    xg_for_10 = lastN_mean(xg_for, FORM_N_SHORT),
    xg_against_10 = lastN_mean(xg_against, FORM_N_SHORT),
    b2b_rate_10 = mean(tail(replace_na(b2b, 0), FORM_N_SHORT), na.rm = TRUE),
    .groups="drop"
  )
  form_long <- tg %>% group_by(team) %>% summarise(
    xg_for_25 = lastN_mean(xg_for, FORM_N_LONG),
    xg_against_25 = lastN_mean(xg_against, FORM_N_LONG),
    b2b_rate_25 = mean(tail(replace_na(b2b, 0), FORM_N_LONG), na.rm = TRUE),
    .groups="drop"
  )
  
  form_features <- full_join(form_short, form_long, by = "team") %>%
    mutate(
      z_xgf_10 = zscore(xg_for_10),
      z_xga_10 = zscore(xg_against_10),
      z_xgf_25 = zscore(xg_for_25),
      z_xga_25 = zscore(xg_against_25),
      z_b2b_10 = zscore(b2b_rate_10),
      z_b2b_25 = zscore(b2b_rate_25)
    ) %>%
    select(team, z_xgf_10, z_xga_10, z_xgf_25, z_xga_25, z_b2b_10, z_b2b_25)
}

team_ratings <- ratings
if (!is.null(form_features)) {
  team_ratings <- team_ratings %>%
    left_join(form_features, by = "team") %>%
    mutate(
      attack = attack +
        FORM_ALPHA_ATK_SHORT * coalesce(z_xgf_10, 0) +
        FORM_ALPHA_ATK_LONG  * coalesce(z_xgf_25, 0),
      defense = defense +
        FORM_ALPHA_DEF_SHORT * (-coalesce(z_xga_10, 0)) +
        FORM_ALPHA_DEF_LONG  * (-coalesce(z_xga_25, 0)),
      attack  = attack - B2B_ALPHA * coalesce(z_b2b_10, 0) * 0.5,
      defense = defense - B2B_ALPHA * coalesce(z_b2b_10, 0) * 0.5
    )
}

# ============ 5) Optional: Special-teams integration ============
if (file.exists("special_teams.rds")) {
  st_raw <- tryCatch(readRDS("special_teams.rds"), error = function(e) NULL)
  
  if (is.data.frame(st_raw) && nrow(st_raw)) {
    zscore <- function(x) {
      s <- sd(x, na.rm = TRUE); m <- mean(x, na.rm = TRUE)
      if (is.finite(s) && s > 0) (x - m) / s else rep(0, length(x))
    }
    
    # Derive pp_strength / pk_strength / st_comp regardless of which columns were saved
    st <- st_raw
    # Prefer already-zscored strengths if present
    if (!"pp_strength" %in% names(st)) {
      if ("pp_xgf60" %in% names(st))      st$pp_strength <- zscore(st$pp_xgf60)
      else if ("pp_gf60" %in% names(st))  st$pp_strength <- zscore(st$pp_gf60)
      else                                st$pp_strength <- 0
    }
    if (!"pk_strength" %in% names(st)) {
      if ("pk_xga60" %in% names(st))      st$pk_strength <- zscore(-st$pk_xga60)
      else if ("pk_ga60" %in% names(st))  st$pk_strength <- zscore(-st$pk_ga60)
      else                                st$pk_strength <- 0
    }
    
    # Composite: use st_comp if present; else st_power; else build 0.6*PP + 0.4*PK
    if (!"st_comp" %in% names(st)) {
      if ("st_power" %in% names(st)) st$st_comp <- st$st_power
      else st$st_comp <- 0.6 * st$pp_strength + 0.4 * st$pk_strength
    }
    
    st2 <- st %>% dplyr::select(team, pp_strength, pk_strength, st_comp)
    
    team_ratings <- team_ratings %>%
      dplyr::left_join(st2, by = "team") %>%
      dplyr::mutate(
        attack = attack + ST_ALPHA_ATK * dplyr::coalesce(pp_strength, 0),
        defense = defense + ST_ALPHA_DEF * dplyr::coalesce(pk_strength, 0),
        power = (0.55 * attack + 0.45 * defense) + ST_ALPHA_POWER * dplyr::coalesce(st_comp, 0)
      ) %>%
      dplyr::select(-pp_strength, -pk_strength, -st_comp)
  } else {
    team_ratings <- team_ratings %>% dplyr::mutate(power = 0.55 * attack + 0.45 * defense)
  }
} else {
  team_ratings <- team_ratings %>% dplyr::mutate(power = 0.55 * attack + 0.45 * defense)
}

# ============ 6) Final guards: ensure spread & tidy ============
# If power is still too flat, rescale to sd=1
p_sd <- sd(team_ratings$power, na.rm = TRUE)
if (!is.finite(p_sd) || p_sd <= MIN_FINAL_SD) {
  message("⚠ power nearly flat after blend. Forcing sd=1 with history core.")
  # revert to history core then scale
  team_ratings <- team_ratings %>%
    select(team, attack, defense, power) %>%
    mutate(power = zscore(power))
}

# Order, sanity tricodes
team_ratings <- team_ratings %>% arrange(desc(power))
if (any(nchar(team_ratings$team) > 3 | is.na(team_ratings$team))) {
  stop("Team normalization failure: expected tricodes in team_ratings$team.")
}

# ---- Final franchise consolidation (ensure 32 teams) ----
if ("ARI" %in% team_ratings$team && "UTA" %in% team_ratings$team) {
  team_ratings <- team_ratings %>%
    mutate(team = ifelse(team == "ARI", "UTA", team)) %>%
    group_by(team) %>%
    summarise(
      attack = mean(attack, na.rm = TRUE),
      defense= mean(defense, na.rm = TRUE),
      power  = mean(power,   na.rm = TRUE),
      .groups = "drop"
    )
}

saveRDS(team_ratings, "team_ratings.rds")
write.csv(team_ratings, "team_ratings.csv", row.names = FALSE)

cat("✅ Saved team_ratings.rds and team_ratings.csv\n")
cat("• Teams:", nrow(team_ratings), "  sd(power)=", round(sd(team_ratings$power), 3), "\n")
if (!is.null(form_features)) {
  cat("ℹ️ Rolling form applied: short=", FORM_N_SHORT, ", long=", FORM_N_LONG,
      " (α_off=", FORM_ALPHA_ATK_SHORT, "/", FORM_ALPHA_ATK_LONG,
      ", α_def=", FORM_ALPHA_DEF_SHORT, "/", FORM_ALPHA_DEF_LONG, ")\n", sep = "")
} else {
  cat("ℹ️ No hist_nhl_games.csv form features.\n")
}
if (file.exists("special_teams.rds")) {
  cat("ℹ️ Special-teams integration enabled (α_power=", ST_ALPHA_POWER,
      ", α_atk=", ST_ALPHA_ATK, ", α_def=", ST_ALPHA_DEF, ")\n", sep = "")
} else {
  cat("ℹ️ No special_teams.rds found → skipping special-teams integration.\n")
}