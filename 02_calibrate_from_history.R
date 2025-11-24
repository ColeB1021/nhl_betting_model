# 02_calibrate_from_history.R
# Robust calibration for win prob (intercept/slope), team HA, and Poisson goal models,
# with explicit mapping diagnostics, a calibration-only ARI→UTA alias, and a safe fallback if ratings have no spread.

suppressPackageStartupMessages({
  library(readr); library(dplyr); library(tibble)
})

# ---------- 0) Load inputs ----------
games_hist   <- readr::read_csv("hist_nhl_games.csv", show_col_types = FALSE)
team_ratings <- readRDS("team_ratings.rds")

# Required columns sanity
req_hist <- c("date","season_end_year","home","away","home_goals","away_goals")
stopifnot(all(req_hist %in% names(games_hist)))
stopifnot(all(c("team","power","attack","defense") %in% names(team_ratings)))

# Normalize teams to uppercase tricodes (just in case)
games_hist <- games_hist %>%
  mutate(home = toupper(trimws(home)),
         away = toupper(trimws(away)))

team_ratings <- team_ratings %>%
  mutate(team = toupper(trimws(team)))

# ---------- 0.5) Calibration-only alias: map legacy ARI to current UTA ----------
alias_map <- c("ARI" = "UTA")
alias_hist_code <- function(x) {
  x <- toupper(trimws(x))
  ifelse(x %in% names(alias_map), unname(alias_map[x]), x)
}

games_hist_alias <- games_hist %>%
  mutate(home = alias_hist_code(home),
         away = alias_hist_code(away))

if (any(games_hist$home != games_hist_alias$home | games_hist$away != games_hist_alias$away)) {
  message("↪ Applied calibration-only alias (history → ratings): ARI → UTA")
}

# ---------- 1) Coverage / mapping diagnostics ----------
teams_hist_raw  <- sort(unique(c(games_hist$home, games_hist$away)))
teams_hist_ali  <- sort(unique(c(games_hist_alias$home, games_hist_alias$away)))
teams_rate      <- sort(unique(team_ratings$team))

missing_in_ratings_before <- setdiff(teams_hist_raw, teams_rate)
missing_in_ratings_after  <- setdiff(teams_hist_ali, teams_rate)
missing_in_hist           <- setdiff(teams_rate, teams_hist_ali)

if (length(missing_in_ratings_before)) {
  message("⚠ Teams in history (pre-alias) but NOT in team_ratings: ",
          paste(missing_in_ratings_before, collapse = ", "))
}
if (length(missing_in_ratings_after)) {
  message("⚠ Teams in history (post-alias) but NOT in team_ratings: ",
          paste(missing_in_ratings_after, collapse = ", "))
}
if (length(missing_in_hist)) {
  message("ℹ Teams present in team_ratings but not in (aliased) hist: ",
          paste(missing_in_hist, collapse = ", "))
}

cov_home <- mean(unique(games_hist_alias$home) %in% team_ratings$team)
cov_away <- mean(unique(games_hist_alias$away) %in% team_ratings$team)
message(sprintf("Coverage — ratings vs hist (post-alias): home=%.3f, away=%.3f", cov_home, cov_away))

# ---------- 2) Build calibration frame using aliased history ----------
mk_cal_df <- function(rate_df, gh) {
  gh %>%
    mutate(
      ph = rate_df$power[match(home, rate_df$team)],
      pa = rate_df$power[match(away, rate_df$team)],
      rd = ph - pa,
      home_win = as.integer(home_goals > away_goals)
    ) %>%
    filter(is.finite(rd), is.finite(home_win))
}

cal_df <- mk_cal_df(team_ratings, games_hist_alias)

if (nrow(cal_df) < 100) {
  stop("Not enough valid rows for calibration after mapping. ",
       "Check hist_nhl_games.csv and team_ratings alignment.")
}

rd_sd   <- sd(cal_df$rd, na.rm = TRUE)
rd_mean <- mean(cal_df$rd, na.rm = TRUE)

# ---------- 3) If rd has no spread, build a fallback power proxy from history ----------
if (!is.finite(rd_sd) || rd_sd < 1e-6) {
  message("⚠ Detected near-zero spread in rd from team_ratings. Building fallback power from history…")
  
  have_xg <- all(c("home_xg","away_xg") %in% names(games_hist_alias))
  
  # Team-game long frame (use aliased history)
  home_rows <- games_hist_alias %>%
    transmute(team = home, opp = away,
              xg_for = if (have_xg) home_xg else NA_real_,
              xg_against = if (have_xg) away_xg else NA_real_,
              gf = home_goals, ga = away_goals)
  away_rows <- games_hist_alias %>%
    transmute(team = away, opp = home,
              xg_for = if (have_xg) away_xg else NA_real_,
              xg_against = if (have_xg) home_xg else NA_real_,
              gf = away_goals, ga = home_goals)
  
  tg <- bind_rows(home_rows, away_rows)
  
  fallback <- tg %>%
    group_by(team) %>%
    summarise(
      n = n(),
      xg_diff_g  = if (have_xg) mean(xg_for - xg_against, na.rm = TRUE) else NA_real_,
      gd_g       = mean(gf - ga, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    mutate(
      power_proxy = dplyr::coalesce(xg_diff_g, gd_g),
      power_proxy = ifelse(is.finite(power_proxy), power_proxy, 0)
    )
  
  s <- sd(fallback$power_proxy, na.rm = TRUE); m <- mean(fallback$power_proxy, na.rm = TRUE)
  if (!is.finite(s) || s == 0) {
    stop("Fallback power is still degenerate (no variation in historical differentials). ",
         "Please inspect hist_nhl_games.csv.")
  }
  
  fallback <- fallback %>%
    mutate(power_fallback = (power_proxy - m) / s) %>%
    select(team, power_fallback)
  
  rate_fallback <- team_ratings %>%
    left_join(fallback, by = "team") %>%
    mutate(power_eff = dplyr::coalesce(power_fallback, power)) %>%
    select(team, power = power_eff, attack, defense)
  
  cal_df <- mk_cal_df(rate_fallback, games_hist_alias)
  
  rd_sd   <- sd(cal_df$rd, na.rm = TRUE)
  rd_mean <- mean(cal_df$rd, na.rm = TRUE)
  
  if (!is.finite(rd_sd) || rd_sd < 1e-6) {
    stop("Even fallback power has ~no spread. Aborting calibration. ",
         "→ Check that hist_nhl_games.csv has multiple teams and non-constant differentials.")
  }
  
  message("✅ Fallback power established (calibration only).")
}

# ---------- 4) Logistic calibration: P(home win) ----------
cal_df <- cal_df %>% mutate(rd_z = (rd - rd_mean) / rd_sd)

fit_ok <- TRUE
glm_cal <- tryCatch(
  glm(home_win ~ rd_z, family = binomial(),
      data = cal_df, control = glm.control(maxit = 50, epsilon = 1e-8)),
  error   = function(e) { fit_ok <<- FALSE; NULL },
  warning = function(w) { invokeRestart("muffleWarning") }
)

a_z <- NA_real_; b_z <- NA_real_
if (fit_ok && !is.null(glm_cal)) {
  coefs <- suppressWarnings(coef(glm_cal))
  if (is.numeric(coefs) && length(coefs) >= 2) {
    a_z <- unname(coefs[1])
    b_z <- unname(coefs[2])
  }
}
if (!is.finite(a_z) || !is.finite(b_z)) {
  # weak-prior fallback
  p_hw <- mean(cal_df$home_win, na.rm = TRUE)
  p_hw <- min(max(p_hw, 1e-6), 1 - 1e-6)
  a_z  <- qlogis(p_hw)
  b_z  <- 0.50
}

# Convert back to original rd scale
intercept <- a_z - b_z * rd_mean / rd_sd
slope     <- b_z / rd_sd

# ---------- 5) Team-specific home advantage (shrunk & clipped) ----------
tmp <- cal_df %>% mutate(p_hat = plogis(intercept + slope * rd),
                         resid = home_win - p_hat)

home_adv_map_raw <- tmp %>%
  group_by(home) %>%
  summarise(ha = mean(resid), n = n(), .groups = "drop")

lambda <- 50
home_adv_map <- home_adv_map_raw %>%
  mutate(ha_shrunk = ha * n / (n + lambda),
         ha_shrunk = pmax(pmin(ha_shrunk, 0.08), -0.08)) %>%
  { setNames(.$ha_shrunk, .$home) }

# ---------- 6) Fit Poisson goal models (use aliased history for matching) ----------
have_xg <- all(c("home_xg","away_xg") %in% names(games_hist_alias))

df_goals <- games_hist_alias %>%
  mutate(
    att_h = team_ratings$attack[match(home, team_ratings$team)],
    def_h = team_ratings$defense[match(home, team_ratings$team)],
    att_a = team_ratings$attack[match(away, team_ratings$team)],
    def_a = team_ratings$defense[match(away, team_ratings$team)],
    hxg   = if (have_xg) home_xg else NA_real_,
    axg   = if (have_xg) away_xg else NA_real_
  ) %>%
  filter(is.finite(att_h), is.finite(def_h), is.finite(att_a), is.finite(def_a))

df_goals <- df_goals %>%
  mutate(
    hxg = ifelse(is.na(hxg), 0, hxg),
    axg = ifelse(is.na(axg), 0, axg)
  )

hxg_mean <- mean(df_goals$hxg, na.rm = TRUE)
axg_mean <- mean(df_goals$axg, na.rm = TRUE)

df_goals <- df_goals %>%
  mutate(
    hxg_c = hxg - hxg_mean,
    axg_c = axg - axg_mean
  )

fit_home_goals <- glm(
  home_goals ~ att_h + def_a + hxg_c,
  family = poisson(link = "log"),
  data = df_goals
)

fit_away_goals <- glm(
  away_goals ~ att_a + def_h + axg_c,
  family = poisson(link = "log"),
  data = df_goals
)

# Global total scaler to match observed mean
obs_total_mean <- mean(df_goals$home_goals + df_goals$away_goals, na.rm = TRUE)
pred_total_mean <- mean(
  predict(fit_home_goals, type = "response") +
    predict(fit_away_goals, type = "response"),
  na.rm = TRUE
)
goal_total_scale <- as.numeric(obs_total_mean / pred_total_mean)

# ---------- 7) Save artifacts ----------
cal <- list(
  intercept = intercept,
  slope     = slope,
  hxg_mean  = hxg_mean,
  axg_mean  = axg_mean
)
saveRDS(cal,               "calibration_params.rds")
saveRDS(home_adv_map,      "home_adv_map.rds")
saveRDS(fit_home_goals,    "fit_home_goals.rds")
saveRDS(fit_away_goals,    "fit_away_goals.rds")
saveRDS(goal_total_scale,  "goal_total_scale.rds")

# ---------- 8) Diagnostics ----------
safe_aic <- function(m) tryCatch(AIC(m), error = function(...) NA_real_)
mu_home_bar <- mean(predict(fit_home_goals, type = "response"))
mu_away_bar <- mean(predict(fit_away_goals, type = "response"))

cat(sprintf(
  "✅ Saved calibration_params.rds (intercept=%.4f, slope=%.4f), home_adv_map.rds (%d teams)\n",
  intercept, slope, length(home_adv_map)
))
cat(sprintf(
  "✅ Saved fit_home_goals.rds (AIC=%.1f) & fit_away_goals.rds (AIC=%.1f); goal_total_scale=%.3f\n",
  safe_aic(fit_home_goals), safe_aic(fit_away_goals), goal_total_scale
))
cat(sprintf(
  "ℹ️ Mean predicted goals (pre-scale): home=%.2f, away=%.2f, total=%.2f\n",
  mu_home_bar, mu_away_bar, mu_home_bar + mu_away_bar
))