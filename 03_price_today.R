# 03_price_today.R
suppressPackageStartupMessages({
  library(readr); library(dplyr); library(stringr); library(tibble)
  library(lubridate); library(janitor)
})

# ===== Load artifacts =====
team_ratings <- readRDS("team_ratings.rds")

cal <- readRDS("calibration_params.rds")
intercept <- cal$intercept
slope     <- cal$slope
hxg_mean  <- cal$hxg_mean
axg_mean  <- cal$axg_mean

home_adv_map     <- if (file.exists("home_adv_map.rds")) readRDS("home_adv_map.rds") else NULL
fit_home_goals   <- readRDS("fit_home_goals.rds")
fit_away_goals   <- readRDS("fit_away_goals.rds")
goal_total_scale <- readRDS("goal_total_scale.rds")

# Optional: goalie adjustments
goalie_adj <- if (file.exists("goalie_adj.rds")) readRDS("goalie_adj.rds") else NULL
has_goalie_adj <- is.list(goalie_adj) && all(c("gsax60_z","mins") %in% names(goalie_adj))

# ===== Tunables =====
GOALIE_GOAL_SHIFT_PER_SD <- 0.12
GOALIE_MINUTES_REF       <- 900
GOALIE_MAX_ABS_SHIFT     <- 0.40
MIN_MINUTES_FOR_EFFECT   <- 180

B2B_OFF_PENALTY <- 0.05
B2B_DEF_PENALTY <- 0.05
CLIP_MIN_GOALS  <- 0.20
CLIP_MAX_GOALS  <- 7.00

EDGE_THRESHOLD  <- 0.04  # 4%

REST_MAX_DAYS_DIFF       <- 3
REST_WIN_PROB_PER_DAY    <- 0.015  # ~1.5% win prob per rest-day
REST_GOAL_SHIFT_PER_DAY  <- 0.04   # goals added to more rested, removed from less rested

# ===== Helpers =====
clean_schedule_csv <- function(input_path = "today_schedule.csv",
                               output_path = "today_schedule_clean.csv") {
  raw <- read_file_raw(input_path)
  raw <- raw[raw != as.raw(0x00)]
  txt <- rawToChar(raw)
  txt <- gsub("\r\n?", "\n", txt, perl = TRUE)
  txt <- gsub("[\u201C\u201D]", "\"", txt, perl = TRUE)
  txt <- gsub("\t|;", ",", txt)
  txt <- trimws(txt)
  writeLines(txt, output_path, useBytes = TRUE)
  output_path
}

to_american <- function(dec)
  ifelse(dec >= 2, round((dec - 1) * 100), round(-100 / (dec - 1)))

american_to_implied <- function(us) {
  x <- suppressWarnings(as.numeric(us))
  ifelse(is.na(x), NA_real_,
         ifelse(x > 0, 100/(x+100), -x/(-x+100)))
}

american_to_decimal <- function(us) {
  x <- suppressWarnings(as.numeric(us))
  ifelse(is.na(x), NA_real_,
         ifelse(x > 0, 1 + x/100, 1 + 100/(-x)))
}

parse_date_vec <- function(x) {
  x <- as.character(x)
  is_num <- grepl("^[0-9]+(\\.[0-9]+)?$", x)
  out <- rep(as.Date(NA), length(x))
  if (any(is_num, na.rm = TRUE)) {
    out[is_num] <- as.Date(as.numeric(x[is_num]), origin = "1899-12-30")
  }
  if (any(!is_num, na.rm = TRUE)) {
    ymd_try <- suppressWarnings(ymd(x[!is_num]))
    mdy_try <- suppressWarnings(mdy(x[!is_num]))
    out[!is_num] <- dplyr::coalesce(ymd_try, mdy_try)
  }
  out
}

# ===== Rest days map from history (last game per team) =====
get_rest_days_map <- function(hist_path = "hist_nhl_games.csv", slate_date) {
  if (!file.exists(hist_path)) return(setNames(integer(0), character(0)))
  hg <- readr::read_csv(hist_path, show_col_types = FALSE) |>
    dplyr::mutate(
      date = as.Date(date),
      home = toupper(trimws(home)),
      away = toupper(trimws(away))
    ) |>
    dplyr::filter(!is.na(date), !is.na(home), !is.na(away))
  
  if (!nrow(hg)) return(setNames(integer(0), character(0)))
  
  last_dates <- dplyr::bind_rows(
    hg |> dplyr::select(team = home, date),
    hg |> dplyr::select(team = away, date)
  ) |>
    dplyr::group_by(team) |>
    dplyr::summarise(last_game = max(date, na.rm = TRUE), .groups = "drop")
  
  rd <- as.integer(as.Date(slate_date) - last_dates$last_game)
  rd[!is.finite(rd)] <- NA_integer_
  setNames(rd, last_dates$team)
}

# Row-level rest lookup
get_row_rest_days <- function(sched_row, rest_days_map) {
  # default: NA
  h_rd <- if ("home_rest_days" %in% names(sched_row))
    suppressWarnings(as.integer(sched_row$home_rest_days)) else NA_integer_
  a_rd <- if ("away_rest_days" %in% names(sched_row))
    suppressWarnings(as.integer(sched_row$away_rest_days)) else NA_integer_
  
  if (!is.finite(h_rd) && length(rest_days_map)) {
    h_nm <- as.character(sched_row$home)
    if (!is.na(h_nm) && nchar(h_nm)) {
      h_val <- rest_days_map[[h_nm]]
      h_rd <- if (is.null(h_val)) NA_integer_ else as.integer(h_val)
    }
  }
  if (!is.finite(a_rd) && length(rest_days_map)) {
    a_nm <- as.character(sched_row$away)
    if (!is.na(a_nm) && nchar(a_nm)) {
      a_val <- rest_days_map[[a_nm]]
      a_rd <- if (is.null(a_val)) NA_integer_ else as.integer(a_val)
    }
  }
  if (!is.finite(h_rd)) h_rd <- NA_integer_
  if (!is.finite(a_rd)) a_rd <- NA_integer_
  list(home_rest_days = h_rd, away_rest_days = a_rd)
}

# ===== Goalie effect =====
goalie_effect <- function(name) {
  # No adj object or empty → no effect
  if (!has_goalie_adj || is.null(goalie_adj) || !length(goalie_adj$gsax60_z)) {
    return(c(0, NA_real_, 0, 0))
  }
  if (is.na(name) || !nzchar(name)) return(c(0, NA_real_, 0, 0))
  
  nm <- toupper(trimws(name))
  
  # Build maps only if we actually have names
  gsax_vec <- goalie_adj$gsax60_z
  mins_vec <- goalie_adj$mins
  
  if (is.null(names(gsax_vec)) || is.null(names(mins_vec))) {
    # No names: we can't safely match by goalie name → bail out
    return(c(0, NA_real_, 0, 0))
  }
  
  z_map    <- setNames(unname(gsax_vec), toupper(names(gsax_vec)))
  mins_map <- setNames(unname(mins_vec), toupper(names(mins_vec)))
  
  # If goalie name not present in map → no effect
  if (!nm %in% names(z_map) || !nm %in% names(mins_map)) {
    return(c(0, NA_real_, 0, 0))
  }
  
  z    <- unname(z_map[[nm]])
  mins <- unname(mins_map[[nm]])
  
  if (is.na(z) || is.na(mins)) return(c(0, NA_real_, 0, 0))
  
  w <- pmin(1, mins / GOALIE_MINUTES_REF)
  shift <- w * GOALIE_GOAL_SHIFT_PER_SD * z
  shift <- max(-GOALIE_MAX_ABS_SHIFT, min(GOALIE_MAX_ABS_SHIFT, shift))
  c(z, mins, w, shift)
}

# ===== Win prob (logit) =====
win_prob <- function(home, away, sched_row = NULL, rest_days_map = NULL) {
  ph <- team_ratings$power[match(home, team_ratings$team)]
  pa <- team_ratings$power[match(away, team_ratings$team)]
  if (is.na(ph) || is.na(pa)) stop("Unknown team in ratings: ", home, " or ", away)
  
  ha <- if (!is.null(home_adv_map) && home %in% names(home_adv_map)) home_adv_map[[home]] else 0
  
  adj <- 0
  
  # Goalies & b2b tilt (on logit scale via rating-diff)
  if (!is.null(sched_row) && nrow(sched_row) == 1) {
    hb2b <- ifelse(is.na(sched_row$home_b2b), 0L, as.integer(sched_row$home_b2b))
    ab2b <- ifelse(is.na(sched_row$away_b2b), 0L, as.integer(sched_row$away_b2b))
    hga  <- ifelse(is.na(sched_row$home_goalie_adj), 0, as.numeric(sched_row$home_goalie_adj))
    aga  <- ifelse(is.na(sched_row$away_goalie_adj), 0, as.numeric(sched_row$away_goalie_adj))
    
    # tiny tilt for existing numeric goalie adj + b2b
    adj <- adj + (aga - hga) * 0.02
    adj <- adj - 0.02 * hb2b + 0.02 * ab2b
  }
  
  # Rest differential adjustment (logit scale)
  if (!is.null(sched_row) && nrow(sched_row) == 1 && !is.null(rest_days_map)) {
    rd_map <- get_row_rest_days(sched_row, rest_days_map)
    if (is.finite(rd_map$home_rest_days) && is.finite(rd_map$away_rest_days)) {
      rest_diff <- rd_map$home_rest_days - rd_map$away_rest_days
      rest_diff <- max(-REST_MAX_DAYS_DIFF, min(REST_MAX_DAYS_DIFF, rest_diff))
      if (!is.na(rest_diff) && rest_diff != 0) {
        delta_logit <- REST_WIN_PROB_PER_DAY * rest_diff
        adj <- adj + (delta_logit / max(1e-9, slope))
      }
    }
  }
  
  rd <- (ph - pa) + ha + adj
  plogis(intercept + slope * rd)
}

# ===== Predicted goals (Poisson GLMs) with rest + goalie shifts =====
predict_goals <- function(home, away, sched_row = NULL, rest_days_map = NULL) {
  att_h <- team_ratings$attack[match(home, team_ratings$team)]
  def_h <- team_ratings$defense[match(home, team_ratings$team)]
  att_a <- team_ratings$attack[match(away, team_ratings$team)]
  def_a <- team_ratings$defense[match(away, team_ratings$team)]
  
  # Use calibration means (no recent-xG history dependence here)
  nd_home <- data.frame(att_h = att_h, def_a = def_a, hxg_c = 0)
  nd_away <- data.frame(att_a = att_a, def_h = def_h, axg_c = 0)
  
  mu_home <- as.numeric(predict(fit_home_goals, newdata = nd_home, type = "response")) * goal_total_scale
  mu_away <- as.numeric(predict(fit_away_goals, newdata = nd_away, type = "response")) * goal_total_scale
  
  # Rest → goals
  if (!is.null(sched_row) && nrow(sched_row) == 1 && !is.null(rest_days_map)) {
    rd_map <- get_row_rest_days(sched_row, rest_days_map)
    if (is.finite(rd_map$home_rest_days) && is.finite(rd_map$away_rest_days)) {
      rest_diff <- rd_map$home_rest_days - rd_map$away_rest_days
      rest_diff <- max(-REST_MAX_DAYS_DIFF, min(REST_MAX_DAYS_DIFF, rest_diff))
      if (!is.na(rest_diff) && rest_diff != 0) {
        mu_home <- mu_home + REST_GOAL_SHIFT_PER_DAY * rest_diff
        mu_away <- mu_away - REST_GOAL_SHIFT_PER_DAY * rest_diff
      }
    }
  }
  
  # schedule adjustments + legacy numeric goalie adj if present
  h_goalie <- NA_character_; a_goalie <- NA_character_
  if (!is.null(sched_row) && nrow(sched_row) == 1) {
    hb2b <- ifelse(is.na(sched_row$home_b2b), 0L, as.integer(sched_row$home_b2b))
    ab2b <- ifelse(is.na(sched_row$away_b2b), 0L, as.integer(sched_row$away_b2b))
    hga  <- ifelse(is.na(sched_row$home_goalie_adj), 0, as.numeric(sched_row$home_goalie_adj))
    aga  <- ifelse(is.na(sched_row$away_goalie_adj), 0, as.numeric(sched_row$away_goalie_adj))
    
    mu_home <- mu_home - B2B_OFF_PENALTY * hb2b + B2B_DEF_PENALTY * ab2b + aga
    mu_away <- mu_away - B2B_OFF_PENALTY * ab2b + B2B_DEF_PENALTY * hb2b + hga
    
    h_goalie <- if ("home_goalie" %in% names(sched_row)) as.character(sched_row$home_goalie) else NA_character_
    a_goalie <- if ("away_goalie" %in% names(sched_row)) as.character(sched_row$away_goalie) else NA_character_
  }
  
  # goalie quality shifts (better goalie → reduces opponent goals)
  h_eff <- goalie_effect(h_goalie)
  a_eff <- goalie_effect(a_goalie)
  mu_away <- mu_away - h_eff[4]
  mu_home <- mu_home - a_eff[4]
  
  mu_home <- pmax(CLIP_MIN_GOALS, pmin(CLIP_MAX_GOALS, mu_home))
  mu_away <- pmax(CLIP_MIN_GOALS, pmin(CLIP_MAX_GOALS, mu_away))
  
  list(
    mu_home = mu_home, mu_away = mu_away,
    h_goalie = h_goalie, a_goalie = a_goalie,
    h_goalie_shift = as.numeric(h_eff[4]),
    a_goalie_shift = as.numeric(a_eff[4])
  )
}

# ===== Totals pricing via Poisson convolution =====
poisson_total_pmf <- function(mu_home, mu_away, tail_prob = 1e-6) {
  kmax_h <- qpois(1 - tail_prob/2, mu_home)
  kmax_a <- qpois(1 - tail_prob/2, mu_away)
  kmax   <- kmax_h + kmax_a
  ph <- dpois(0:kmax_h, mu_home)
  pa <- dpois(0:kmax_a, mu_away)
  pmf <- convolve(ph, rev(pa), type = "open")
  tibble(total = 0:kmax, prob = pmax(pmin(pmf, 1), 0))
}

prob_total_over <- function(mu_home, mu_away, line) {
  if (is.na(line)) return(NA_real_)
  pmf <- poisson_total_pmf(mu_home, mu_away)
  thresh <- if (abs(line - round(line)) < 1e-9) (as.integer(round(line)) + 1L) else (as.integer(floor(line) + 1L))
  sum(pmf$prob[pmf$total >= thresh])
}

prob_total_under <- function(mu_home, mu_away, line) {
  if (is.na(line)) return(NA_real_)
  pmf <- poisson_total_pmf(mu_home, mu_away)
  thresh <- if (abs(line - round(line)) < 1e-9) (as.integer(round(line)) - 1L) else (as.integer(floor(line)))
  sum(pmf$prob[pmf$total <= thresh])
}

# ===== Read & normalize schedule =====
clean_path <- clean_schedule_csv("today_schedule.csv", "today_schedule_clean.csv")
sched <- readr::read_csv(clean_path, show_col_types = FALSE) |> janitor::clean_names()
names(sched) <- tolower(names(sched)) |> stringr::str_trim()

# Drop fully-empty rows
sched <- sched |> dplyr::filter(!(is.na(home) & is.na(away)))

if (!nrow(sched)) stop("today_schedule.csv appears to have no valid rows (home/away both NA).")

# ensure required columns exist
for (col in c("date","home","away","home_us","away_us","total","over_us","under_us",
              "home_b2b","away_b2b","home_goalie_adj","away_goalie_adj","home_goalie","away_goalie",
              "home_rest_days","away_rest_days")) {
  if (!col %in% names(sched)) sched[[col]] <- NA
}

sched <- sched |>
  mutate(
    date = parse_date_vec(date),
    home = toupper(str_trim(home)),
    away = toupper(str_trim(away)),
    home_goalie = ifelse(is.na(home_goalie), NA_character_, as.character(home_goalie)),
    away_goalie = ifelse(is.na(away_goalie), NA_character_, as.character(away_goalie)),
    home_us  = suppressWarnings(as.numeric(home_us)),
    away_us  = suppressWarnings(as.numeric(away_us)),
    total    = suppressWarnings(as.numeric(total)),
    over_us  = suppressWarnings(as.numeric(over_us)),
    under_us = suppressWarnings(as.numeric(under_us))
  ) |>
  filter(!is.na(date))

if (!nrow(sched)) stop("today_schedule_clean.csv has no rows with a parsable 'date'.")

# enforce exactly one slate date, guard old 2011 bug
slate_dates <- unique(sched$date)
if (length(slate_dates) != 1) {
  message("Found these dates in schedule:\n"); print(table(sched$date, useNA = "ifany"))
  stop("today_schedule.csv should have exactly one slate date (YYYY-MM-DD)")
}
slate_date <- slate_dates[[1]]
if (as.integer(format(slate_date, "%Y")) < 2015) {
  message("⚠ Detected suspicious slate date ", as.character(slate_date), " — overriding to today's date.")
  slate_date <- Sys.Date()
}
date_str   <- format(slate_date, "%Y-%m-%d")
year_dir   <- format(slate_date, "%Y")

# ===== Build rest-days map =====
rest_days_map <- get_rest_days_map("hist_nhl_games.csv", slate_date)

# ===== Safety checks =====
if (any(!sched$home %in% team_ratings$team | !sched$away %in% team_ratings$team)) {
  bad <- sched |> filter(!home %in% team_ratings$team | !away %in% team_ratings$team) |>
    select(home, away)
  stop("Schedule contains teams not found in team_ratings:\n", paste0(capture.output(print(bad)), collapse="\n"))
}
if (is.null(intercept) || is.null(slope) || is.na(intercept) || is.na(slope)) {
  stop("Calibration params (intercept/slope) are missing or NA.")
}

# ===== One-row pricing + edges =====
price_matchup <- function(home, away, sched_row, rest_days_map) {
  p <- win_prob(home, away, sched_row, rest_days_map)
  fair_home_us <- to_american(1 / p)
  fair_away_us <- to_american(1 / (1 - p))
  
  g <- predict_goals(home, away, sched_row, rest_days_map)
  mu_home <- as.numeric(g$mu_home); mu_away <- as.numeric(g$mu_away)
  
  # market (sides)
  home_mkt <- suppressWarnings(as.numeric(sched_row$home_us))
  away_mkt <- suppressWarnings(as.numeric(sched_row$away_us))
  home_imp <- american_to_implied(home_mkt)
  away_imp <- american_to_implied(away_mkt)
  home_dec <- american_to_decimal(home_mkt)
  away_dec <- american_to_decimal(away_mkt)
  
  home_edge <- ifelse(is.na(home_imp), NA_real_, round(p - home_imp, 3))
  away_edge <- ifelse(is.na(away_imp), NA_real_, round((1 - p) - away_imp, 3))
  ev_home   <- ifelse(is.na(home_dec), NA_real_, round(p * (home_dec - 1) - (1 - p), 3))
  ev_away   <- ifelse(is.na(away_dec), NA_real_, round((1 - p) * (away_dec - 1) - p, 3))
  
  # totals pricing + edges
  total_line <- suppressWarnings(as.numeric(sched_row$total))
  over_us    <- suppressWarnings(as.numeric(sched_row$over_us))
  under_us   <- suppressWarnings(as.numeric(sched_row$under_us))
  
  p_over  <- prob_total_over(mu_home, mu_away, total_line)
  p_under <- prob_total_under(mu_home, mu_away, total_line)
  fair_over_us  <- ifelse(is.na(total_line) || is.na(p_over),  NA_integer_, to_american(1 / p_over))
  fair_under_us <- ifelse(is.na(total_line) || is.na(p_under), NA_integer_, to_american(1 / p_under))
  
  over_imp  <- american_to_implied(over_us)
  under_imp <- american_to_implied(under_us)
  ev_over   <- ifelse(is.na(over_us)  | is.na(p_over),  NA_real_,
                      round(p_over  * (american_to_decimal(over_us)  - 1) - (1 - p_over),  3))
  ev_under  <- ifelse(is.na(under_us) | is.na(p_under), NA_real_,
                      round(p_under * (american_to_decimal(under_us) - 1) - (1 - p_under), 3))
  
  # recommendations
  bet_side <- if (!is.na(home_edge) && home_edge >= EDGE_THRESHOLD) {
    paste0("HOME ", home, " (edge ", sprintf("%.1f%%", 100*home_edge), ")")
  } else if (!is.na(away_edge) && away_edge >= EDGE_THRESHOLD) {
    paste0("AWAY ", away, " (edge ", sprintf("%.1f%%", 100*away_edge), ")")
  } else NA_character_
  
  over_edge  <- if (!is.na(over_imp))  round(p_over  - over_imp,  3) else NA_real_
  under_edge <- if (!is.na(under_imp)) round(p_under - under_imp, 3) else NA_real_
  bet_total <- if (!is.na(total_line) && !is.na(over_edge) && over_edge >= EDGE_THRESHOLD) {
    paste0("OVER ", total_line, " (edge ", sprintf("%.1f%%", 100*over_edge), ")")
  } else if (!is.na(total_line) && !is.na(under_edge) && under_edge >= EDGE_THRESHOLD) {
    paste0("UNDER ", total_line, " (edge ", sprintf("%.1f%%", 100*under_edge), ")")
  } else NA_character_
  
  tibble(
    home, away,
    p_home    = round(p, 3),
    p_away    = round(1 - p, 3),
    home_line = ifelse(fair_home_us > 0, paste0("+", fair_home_us), as.character(fair_home_us)),
    away_line = ifelse(fair_away_us > 0, paste0("+", fair_away_us), as.character(fair_away_us)),
    mu_home   = round(mu_home, 2),
    mu_away   = round(mu_away, 2),
    mu_total  = round(mu_home + mu_away, 2),
    # goalies
    home_goalie       = g$h_goalie,
    home_goalie_shift = round(g$h_goalie_shift, 3),
    away_goalie       = g$a_goalie,
    away_goalie_shift = round(g$a_goalie_shift, 3),
    # market sides
    home_market_us = home_mkt,
    away_market_us = away_mkt,
    home_implied   = round(home_imp, 3),
    away_implied   = round(away_imp, 3),
    ev_home        = ev_home,
    ev_away        = ev_away,
    bet_reco_side  = bet_side,
    # totals
    total          = as.numeric(total_line),
    p_over         = round(p_over, 3),
    p_under        = round(p_under, 3),
    fair_over_us   = ifelse(is.na(fair_over_us), NA_character_,
                            ifelse(fair_over_us > 0, paste0("+", fair_over_us), as.character(fair_over_us))),
    fair_under_us  = ifelse(is.na(fair_under_us), NA_character_,
                            ifelse(fair_under_us > 0, paste0("+", fair_under_us), as.character(fair_under_us))),
    over_market_us  = over_us,
    under_market_us = under_us,
    over_implied    = round(over_imp, 3),
    under_implied   = round(under_imp, 3),
    ev_over         = ev_over,
    ev_under        = ev_under,
    bet_reco_total  = bet_total
  )
}

# ===== Price the slate =====
rows <- seq_len(nrow(sched))
prices <- dplyr::bind_rows(lapply(rows, function(i) {
  r <- sched[i, , drop = FALSE]
  price_matchup(r$home, r$away, sched_row = r, rest_days_map = rest_days_map)
})) |>
  mutate(date = slate_date) |>
  select(
    date, home, away,
    p_home, p_away, home_line, away_line,
    mu_home, mu_away, mu_total,
    home_goalie, home_goalie_shift, away_goalie, away_goalie_shift,
    total, p_over, p_under, fair_over_us, fair_under_us,
    home_market_us, away_market_us, home_implied, away_implied,
    ev_home, ev_away, bet_reco_side,
    over_market_us, under_market_us, over_implied, under_implied,
    ev_over, ev_under, bet_reco_total
  )

# ===== Write outputs =====
readr::write_csv(prices, "today_priced.csv")
dir.create(file.path("slates", year_dir), recursive = TRUE, showWarnings = FALSE)
readr::write_csv(prices,   file.path("slates", year_dir, paste0("priced_",   date_str, ".csv")))
readr::write_csv(sched,    file.path("slates", year_dir, paste0("schedule_", date_str, ".csv")))

message("✅ Priced slate for ", date_str,
        " → wrote today_priced.csv and slates/", year_dir, "/priced_", date_str, ".csv")