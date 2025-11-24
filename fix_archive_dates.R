# fix_archive_dates.R (patched)
suppressPackageStartupMessages({
  library(fs); library(readr); library(dplyr); library(lubridate); library(stringr)
})

# ---- Configuration: add any dates here ----
TARGET_DATES <- as.Date(c(
  "2025-11-02","2025-11-03","2025-11-04","2025-11-05","2025-11-06",
  "2025-11-07","2025-11-08","2025-11-10"
))

# ---- Helpers ----
infer_date_from_vec <- function(v) {
  v <- v[!is.na(v)]
  if (!length(v)) return(NA_Date_)
  if (inherits(v, "Date")) return(as.Date(v[1]))
  v_chr <- as.character(v)
  if (all(grepl("^\\d+(\\.\\d+)?$", v_chr))) {
    return(suppressWarnings(as.Date(as.numeric(v_chr[1]), origin = "1899-12-30")))
  }
  d <- suppressWarnings(ymd(v_chr[1])); if (!is.na(d)) return(d)
  d <- suppressWarnings(mdy(v_chr[1])); if (!is.na(d)) return(d)
  NA_Date_
}

read_date_safe <- function(path) {
  df <- tryCatch(readr::read_csv(path, show_col_types = FALSE), error = function(e) NULL)
  if (is.null(df) || !"date" %in% names(df)) return(NA_Date_)
  infer_date_from_vec(df$date)
}

rewrite_dates_if_needed <- function(path, correct_date) {
  correct_date <- as.Date(correct_date)
  df <- tryCatch(readr::read_csv(path, show_col_types = FALSE), error = function(e) NULL)
  if (is.null(df)) return(FALSE)
  if (!"date" %in% names(df)) return(FALSE)
  df$date <- correct_date
  tryCatch({ readr::write_csv(df, path); TRUE }, error = function(e) FALSE)
}

closest_by_mtime <- function(candidates, target_date) {
  if (!length(candidates)) return(NA_character_)
  mt <- file_info(candidates)$modification_time
  idx <- which.min(abs(as.numeric(mt - as.POSIXct(target_date))))
  candidates[idx]
}

refile_pair <- function(priced_path, correct_date) {
  if (is.na(priced_path) || !file_exists(priced_path)) return(FALSE)
  correct_date <- as.Date(correct_date)
  
  dir_old  <- path_dir(priced_path)
  base_old <- path_ext_remove(path_file(priced_path))
  sched_guess <- path(dir_old, paste0(sub("^priced_", "schedule_", base_old, ignore.case = TRUE), ".csv"))
  sched_path  <- if (file_exists(sched_guess)) sched_guess else NA_character_
  
  # Normalize internal dates
  rewrite_dates_if_needed(priced_path, correct_date)
  if (!is.na(sched_path)) rewrite_dates_if_needed(sched_path, correct_date)
  
  # Correct destinations (explicit 'format=' to avoid trim confusion)
  y     <- format(correct_date, format = "%Y")
  dstr  <- format(correct_date, format = "%Y-%m-%d")
  dir_new    <- path("slates", y); dir_create(dir_new, recurse = TRUE)
  new_priced <- path(dir_new, paste0("priced_", dstr, ".csv"))
  new_sched  <- if (!is.na(sched_path)) path(dir_new, paste0("schedule_", dstr, ".csv")) else NA_character_
  
  # If already correct, skip
  already_ok <- (priced_path == new_priced) && (is.na(sched_path) || sched_path == new_sched)
  if (already_ok) { message("Already correct: ", new_priced); return(TRUE) }
  
  file_move(priced_path, new_priced)
  if (!is.na(sched_path) && file_exists(sched_path)) file_move(sched_path, new_sched)
  
  message("✔ Refiled slate → ", new_priced,
          if (!is.na(new_sched)) paste0(" ; ", new_sched) else "")
  TRUE
}

# ---- Main ----
all_priced <- dir_ls("slates", recurse = TRUE, type = "file",
                     regexp = "/priced_.*\\.csv$", fail = FALSE)

if (!length(all_priced)) {
  stop("No archived priced files found under slates/.")
}

for (td in TARGET_DATES) {
  td <- as.Date(td)
  y <- format(td, format = "%Y"); dstr <- format(td, format = "%Y-%m-%d")
  target_ok_path <- path("slates", y, paste0("priced_", dstr, ".csv"))
  
  if (file_exists(target_ok_path)) {
    message("✓ Already present for ", dstr, ": ", target_ok_path)
    next
  }
  
  # 1) Try to find a file whose internal date equals td
  candidates <- all_priced
  internal_dates <- sapply(candidates, read_date_safe)
  matches <- candidates[!is.na(internal_dates) & internal_dates == td]
  
  priced_pick <- NA_character_
  
  if (length(matches) >= 1) {
    yrs    <- suppressWarnings(as.integer(basename(dirname(matches))))
    iso_ok <- grepl("^priced_\\d{4}-\\d{2}-\\d{2}\\.csv$", basename(matches))
    # rank: prefer suspicious years (older than 2015) and non-ISO names first
    rank <- (ifelse(is.na(yrs), 1L, as.integer(yrs >= 2015))) + as.integer(iso_ok)  # smaller is better
    priced_pick <- matches[order(rank, decreasing = FALSE)][1]
  } else {
    # 2) Fallback: pick by mod time closest to td among suspicious files
    suspicious <- candidates[
      grepl("/20(0\\d|1[0-4])/", candidates) |
        !grepl("^priced_\\d{4}-\\d{2}-\\d{2}\\.csv$", basename(candidates))
    ]
    priced_pick <- closest_by_mtime(suspicious, td)
  }
  
  if (is.na(priced_pick)) {
    warning("Could not locate a priced file to refile for ", dstr, ". Skipping.")
    next
  }
  
  ok <- refile_pair(priced_pick, td)
  if (!ok) warning("Failed to refile for ", dstr)
}

message("Done.")