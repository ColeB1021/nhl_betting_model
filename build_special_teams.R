# build_special_teams.R
# Input:  2025_2026_team_situations.csv (MoneyPuck)
# Output: special_teams.rds (per-team PP/PK per-60 + z-scores)

suppressPackageStartupMessages({
  library(readr); library(dplyr); library(stringr); library(tidyr); library(tibble)
})

IN_PATH  <- "2025_2026_team_situations.csv"
OUT_PATH <- "special_teams.rds"

# ---------- helpers ----------
safe_rate <- function(n, d) ifelse(is.na(d) | d == 0, NA_real_, n / d)
z         <- function(x) (x - mean(x, na.rm = TRUE)) / sd(x, na.rm = TRUE)

pick_col <- function(df, candidates) {
  nms <- names(df)
  for (cand in candidates) {
    idx <- which(tolower(nms) == tolower(cand))
    if (length(idx) > 0) return(nms[idx[1]])
  }
  for (cand in candidates) {
    idx <- which(startsWith(tolower(nms), tolower(cand)))
    if (length(idx) > 0) return(nms[idx[1]])
  }
  NA_character_
}

# Tricode map (only needed if MoneyPuck outputs full names)
name2code <- c(
  "Anaheim Ducks"="ANA","Arizona Coyotes"="ARI","Boston Bruins"="BOS","Buffalo Sabres"="BUF",
  "Calgary Flames"="CGY","Carolina Hurricanes"="CAR","Chicago Blackhawks"="CHI","Colorado Avalanche"="COL",
  "Columbus Blue Jackets"="CBJ","Dallas Stars"="DAL","Detroit Red Wings"="DET","Edmonton Oilers"="EDM",
  "Florida Panthers"="FLA","Los Angeles Kings"="LAK","Minnesota Wild"="MIN","Montréal Canadiens"="MTL",
  "Montreal Canadiens"="MTL","Nashville Predators"="NSH","New Jersey Devils"="NJD",
  "New York Islanders"="NYI","New York Rangers"="NYR","Ottawa Senators"="OTT",
  "Philadelphia Flyers"="PHI","Pittsburgh Penguins"="PIT","San Jose Sharks"="SJS",
  "Seattle Kraken"="SEA","St Louis Blues"="STL","St. Louis Blues"="STL","Tampa Bay Lightning"="TBL",
  "Toronto Maple Leafs"="TOR","Utah Hockey Club"="UTA","Vancouver Canucks"="VAN",
  "Vegas Golden Knights"="VGK","Washington Capitals"="WSH","Winnipeg Jets"="WPG"
)

looks_like_code <- function(v) {
  v <- toupper(trimws(v))
  all(grepl("^[A-Z]{2,3}$", v) | is.na(v))
}

canonical_situation <- function(v) {
  s <- tolower(trimws(v))
  dplyr::case_when(
    s %in% c("5on4") ~ "PP",
    s %in% c("4on5") ~ "PK",
    s %in% c("5on5") ~ "EV",
    TRUE             ~ "OTHER"
  )
}

# ---------- read & normalize ----------
raw <- read_csv(IN_PATH, show_col_types = FALSE)
names(raw) <- tolower(names(raw))

team_col      <- pick_col(raw, c("team","team...1","team...2","team...3","team...4","name","team_name"))
situation_col <- pick_col(raw, c("situation","state"))
icetime_col   <- pick_col(raw, c("icetime","timeonice","toi","time_on_ice"))
xgf_col       <- pick_col(raw, c("xgoalsfor","xgf","expectedgoalsfor"))
xga_col       <- pick_col(raw, c("xgoalsagainst","xga","expectedgoalsagainst"))
gf_col        <- pick_col(raw, c("goalsfor","gf"))
ga_col        <- pick_col(raw, c("goalsagainst","ga"))

if (any(is.na(c(team_col, situation_col, icetime_col, xgf_col, xga_col, gf_col, ga_col)))) {
  stop("Missing required columns. Found: ", paste(names(raw), collapse = ", "))
}

df <- tibble(
  team      = raw[[team_col]],
  situation = raw[[situation_col]],
  toi_sec   = suppressWarnings(as.numeric(raw[[icetime_col]])),  # MoneyPuck uses SECONDS
  xgoalsfor = suppressWarnings(as.numeric(raw[[xgf_col]])),
  xgoalsagainst = suppressWarnings(as.numeric(raw[[xga_col]])),
  goalsfor  = suppressWarnings(as.numeric(raw[[gf_col]])),
  goalsagainst = suppressWarnings(as.numeric(raw[[ga_col]]))
)

# Map team to tricodes if needed
df <- df %>%
  mutate(team = trimws(team)) %>%
  mutate(team = if (looks_like_code(team)) toupper(team) else name2code[team]) %>%
  mutate(team = toupper(team)) %>%
  filter(!is.na(team), !is.na(situation), !is.na(toi_sec))

# ---------- per-60 by situation (TOI in seconds → per60 uses 3600 * stat / seconds) ----------
by_sit <- df %>%
  transmute(
    team = team,
    situation_raw = situation,
    situation = canonical_situation(situation),
    toi_sec = toi_sec,
    xgf60 = 3600 * safe_rate(xgoalsfor,     toi_sec),
    xga60 = 3600 * safe_rate(xgoalsagainst, toi_sec),
    gf60  = 3600 * safe_rate(goalsfor,      toi_sec),
    ga60  = 3600 * safe_rate(goalsagainst,  toi_sec)
  )

# Strict PP/PK using the 5 labels you confirmed
pp <- by_sit %>%
  filter(situation == "PP") %>%
  group_by(team) %>%
  summarise(
    pp_toi_sec = sum(toi_sec, na.rm = TRUE),
    pp_xgf60   = weighted.mean(xgf60, w = toi_sec, na.rm = TRUE),
    pp_gf60    = weighted.mean(gf60,  w = toi_sec, na.rm = TRUE),
    .groups = "drop"
  )

pk <- by_sit %>%
  filter(situation == "PK") %>%
  group_by(team) %>%
  summarise(
    pk_toi_sec = sum(toi_sec, na.rm = TRUE),
    pk_xga60   = weighted.mean(xga60, w = toi_sec, na.rm = TRUE),
    pk_ga60    = weighted.mean(ga60,  w = toi_sec, na.rm = TRUE),
    .groups = "drop"
  )

st <- full_join(pp, pk, by = "team")

# If empty, print diagnostics
if (!nrow(st)) {
  message("No PP/PK rows found. Sample situations in file:")
  print(head(unique(by_sit$situation_raw), 20))
  stop("Could not derive special-teams aggregates from this MoneyPuck file.")
}

# Optional: require at least ~30 minutes PP/PK time to trust per-60s
MIN_TOI_MIN <- 30
st <- st %>%
  mutate(
    pp_toi_min = pp_toi_sec / 60,
    pk_toi_min = pk_toi_sec / 60
  ) %>%
  mutate(
    pp_xgf60 = ifelse(pp_toi_min < MIN_TOI_MIN, NA_real_, pp_xgf60),
    pp_gf60  = ifelse(pp_toi_min < MIN_TOI_MIN, NA_real_, pp_gf60),
    pk_xga60 = ifelse(pk_toi_min < MIN_TOI_MIN, NA_real_, pk_xga60),
    pk_ga60  = ifelse(pk_toi_min < MIN_TOI_MIN, NA_real_, pk_ga60)
  )

# z-scores and composite (PK flipped so lower against is better)
st <- st %>%
  mutate(
    st_off_raw = coalesce(pp_xgf60, 0),
    st_off_z   = z(st_off_raw),
    st_def_raw = -coalesce(pk_xga60, 0),
    st_def_z   = z(st_def_raw),
    st_power   = 0.6 * st_off_z + 0.4 * st_def_z
  )

# Replace any remaining NAs (e.g., zero PP/PK) with 0 for convenience
st[is.na(st)] <- 0

saveRDS(st, OUT_PATH)
cat("✅ Wrote", OUT_PATH, "with", nrow(st), "teams\n")