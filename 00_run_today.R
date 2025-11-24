# 00_run_today.R — simple daily runner
suppressPackageStartupMessages({ library(fs) })

FORCE_REBUILD <- isTRUE(as.logical(Sys.getenv("FORCE_REBUILD", "FALSE")))

mtime_safe <- function(paths) {
  paths <- as.character(paths)
  out <- rep(as.POSIXct(0, origin = "1970-01-01", tz = "UTC"), length(paths))
  ex <- file_exists(paths)
  if (any(ex)) out[ex] <- file_info(paths[ex])$modification_time
  out
}
rebuild_needed <- function(targets, deps) {
  if (FORCE_REBUILD) return(TRUE)
  targets <- as.character(targets); deps <- as.character(deps)
  if (!all(file_exists(targets))) return(TRUE)
  max(mtime_safe(deps)) > max(mtime_safe(targets))
}
run_step <- function(label, expr) {
  message(label)
  tryCatch(force(expr),
           error = function(e) stop(sprintf("❌ %s failed: %s", label, e$message), call. = FALSE))
  invisible(TRUE)
}

# artifacts & deps
ratings_outputs <- c("team_ratings.rds", "team_ratings.csv")
ratings_deps    <- c(
  "2025_2026_team_situations.csv",   # << was "teams (1).csv"
  "teams (2).csv",
  "01_build_power_ratings.R",
  "special_teams.rds"                # if you rebuild ST it should trigger ratings
)

calib_outputs <- c("calibration_params.rds", "home_adv_map.rds",
                   "fit_home_goals.rds", "fit_away_goals.rds", "goal_total_scale.rds")
calib_deps    <- c("hist_nhl_games.csv", "team_ratings.rds", "02_calibrate_from_history.R")

# (1) rebuild team ratings if needed
if (rebuild_needed(ratings_outputs, ratings_deps)) {
  run_step("Rebuilding power ratings …", source("01_build_power_ratings.R"))
} else {
  message("Power ratings up-to-date ✓")
}

# (2) rebuild calibration & goal models if needed
if (rebuild_needed(calib_outputs, calib_deps)) {
  run_step("Calibrating from history & fitting goal models …", source("02_calibrate_from_history.R"))
} else {
  message("Calibration & goal models up-to-date ✓")
}

# (3) price today (always)
if (!file_exists("today_schedule.csv")) {
  stop("❌ Missing today_schedule.csv. Include columns: date (YYYY-MM-DD), home, away, optional: home_b2b, away_b2b, home_goalie, away_goalie, total")
}
run_step("Pricing today …", source("03_price_today.R"))
message("✅ Priced. Output: today_priced.csv (archived under slates/YYYY/)")