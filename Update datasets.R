update_new_games <- function(existing_df, season_end_year) {
  # get all known game IDs
  existing_ids <- existing_df$game_id
  # fetch new game IDs from hockeyR
  ids <- hockeyR::get_game_ids(season = season_end_year)
  id_col <- if ("game_id" %in% names(ids)) "game_id" else names(ids)[1]
  new_ids <- setdiff(ids[[id_col]], existing_ids)
  
  if (length(new_ids) == 0) {
    message("No new games to add.")
    return(existing_df)
  }
  
  message("Adding ", length(new_ids), " new games...")
  
  new_games <- purrr::map_dfr(new_ids, aggregate_game_team_fast)
  bind_rows(existing_df, new_games) |>
    arrange(date, home_team, away_team)
}

#RUN THIS TO UPDATE GAMES DATASET
games_2025_26 <- update_new_games(games_2025_26, 2026)
saveRDS(games_2025_26, "games_2025_26.rds")