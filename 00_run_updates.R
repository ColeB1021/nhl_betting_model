# 00_run_updates.R — run this AFTER you download fresh NST CSVs (weekly)
suppressPackageStartupMessages({ library(fs) })

FORCE_REBUILD <- TRUE  # force ingest + rebuild when you run this

run_step <- function(label, expr) {
  message(label)
  tryCatch(force(expr),
           error = function(e) stop(sprintf("❌ %s failed: %s", label, e$message), call. = FALSE))
  invisible(TRUE)
}

# (1) ingest NST into hist_nhl_games.csv
run_step("Ingesting Natural Stat Trick games → hist_nhl_games.csv …",
         source("ingest_nst_games.R"))

# (2) rebuild ratings
run_step("Rebuilding power ratings …", source("01_build_power_ratings.R"))

# (3) recalibrate & fit goals
run_step("Calibrating from history & fitting goal models …", source("02_calibrate_from_history.R"))

message("✅ Updates complete. You can now run 00_run_today.R for pricing.")