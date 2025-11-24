# build_goalie_adjustments.R
# Build per-goalie adjustments from MoneyPuck goalie export.
# Input : goalies_season_to_date.csv  (has name, icetime, x_goals, goals, situation)
# Output: goalie_adj.rds with:
#         - gsax60_z: named vector of z-scored GSAx per 60 (goalie -> z)
#         - mins    : named vector of minutes played (goalie -> minutes)
#         - table   : data.frame with goalie, mins, gsax, gsax60, gsax60_z

suppressPackageStartupMessages({
  library(readr); library(dplyr); library(stringr); library(tibble); library(janitor)
})

IN  <- "goalies_season_to_date.csv"
OUT <- "goalie_adj.rds"

# ---------- helpers ----------
pick_col <- function(df, candidates) {
  nms <- names(df)
  # exact case-insensitive match
  for (cand in candidates) {
    hit <- which(tolower(nms) == tolower(cand))
    if (length(hit)) return(nms[hit[1]])
  }
  # permissive prefix match
  for (cand in candidates) {
    hit <- which(startsWith(tolower(nms), tolower(cand)))
    if (length(hit)) return(nms[hit[1]])
  }
  NA_character_
}

zscore <- function(x) {
  x <- as.numeric(x)
  m <- mean(x, na.rm = TRUE)
  s <- sd(x, na.rm = TRUE)
  if (!is.finite(s) || s <= 0) {
    return(rep(0, length(x)))
  }
  (x - m) / s
}

normalize_minutes <- function(x) {
  x <- suppressWarnings(as.numeric(x))
  med <- suppressWarnings(median(x, na.rm = TRUE))
  # If the typical value is > 120, it's almost certainly seconds ⇒ convert to minutes
  if (is.finite(med) && med > 120) x / 60 else x
}

# ---------- load ----------
df_raw <- read_csv(IN, show_col_types = FALSE) |> clean_names()

# Columns present in your file:
#   name, icetime, x_goals, goals, situation (plus others)
goalie_col <- pick_col(df_raw, c("name","goalie","player","goalie_name"))
toi_col    <- pick_col(df_raw, c("icetime","time_on_ice_seconds","timeonice_seconds",
                                 "time_on_ice","timeonice","toi","minutes","min"))
xga_col    <- pick_col(df_raw, c("x_goals","xga","x_goals_against","expected_goals_against"))
ga_col     <- pick_col(df_raw, c("goals","goals_against","ga"))
sit_col    <- pick_col(df_raw, c("situation","state"))

if (is.na(goalie_col) || is.na(toi_col) || is.na(xga_col) || is.na(ga_col)) {
  stop(
    "Could not resolve required columns.\n",
    "Found columns: ", paste(names(df_raw), collapse=", "), "\n",
    "Resolved: goalie=", goalie_col,
    " icetime=", toi_col,
    " x_goals=", xga_col,
    " goals=", ga_col, "\n",
    "→ Please verify the MoneyPuck export headers."
  )
}

df <- tibble(
  goalie    = str_trim(as.character(df_raw[[goalie_col]])),
  icetime   = df_raw[[toi_col]],
  x_goals   = suppressWarnings(as.numeric(df_raw[[xga_col]])),
  goals     = suppressWarnings(as.numeric(df_raw[[ga_col]])),
  situation = if (!is.na(sit_col)) as.character(df_raw[[sit_col]]) else NA_character_
) |>
  filter(!is.na(goalie), nzchar(goalie)) |>
  mutate(mins = normalize_minutes(icetime))

# If we have situation, prefer 'all'; else aggregate everything
if (!all(is.na(df$situation))) {
  has_all <- any(tolower(df$situation) == "all", na.rm = TRUE)
  if (has_all) {
    df_use <- df |> filter(tolower(situation) == "all")
  } else {
    # aggregate across all situations per goalie
    df_use <- df |>
      group_by(goalie) |>
      summarise(
        mins   = sum(mins, na.rm = TRUE),
        x_goals = sum(x_goals, na.rm = TRUE),
        goals   = sum(goals,   na.rm = TRUE),
        .groups = "drop"
      )
  }
} else {
  df_use <- df
}

# Compute GSAx = x_goals - goals (positive = better than expected)
df_use <- df_use |>
  mutate(
    gsax   = x_goals - goals
  )

# If duplicates per goalie remain (e.g., by team split), aggregate
agg <- df_use |>
  group_by(goalie) |>
  summarise(
    mins  = sum(mins,  na.rm = TRUE),
    gsax  = sum(gsax,  na.rm = TRUE),
    .groups = "drop"
  ) |>
  filter(is.finite(mins), mins > 0)

if (!nrow(agg)) stop("No goalies with positive minutes after parsing/aggregation.")

# Per-60 & z
agg <- agg |>
  mutate(
    gsax60   = 60 * gsax / mins,
    gsax60_z = zscore(gsax60)
  )

adj <- list(
  gsax60_z = setNames(agg$gsax60_z, agg$goalie),
  mins     = setNames(agg$mins,     agg$goalie),
  table    = agg
)

saveRDS(adj, OUT)

# Diagnostics
cat("✅ wrote", OUT, "\n")
cat("• Goalies:", nrow(agg), "\n")
cat(sprintf("• Minutes range: %.0f–%.0f\n", min(agg$mins), max(agg$mins)))
cat(sprintf("• GSAx/60 mean=%.3f, sd=%.3f\n", mean(agg$gsax60), sd(agg$gsax60)))
cat("\nTop 5 (best):\n")
print(agg |> arrange(desc(gsax60)) |> select(goalie, mins, gsax, gsax60, gsax60_z) |> head(5))
cat("\nBottom 5 (worst):\n")
print(agg |> arrange(gsax60) |> select(goalie, mins, gsax, gsax60, gsax60_z) |> head(5))