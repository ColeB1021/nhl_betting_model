library(glmnet)
library(dplyr)
library(lubridate)

fit_srs <- function(games, current_end_year = 2026, lambda_decay = 0.008,
                    w_season_current = 1.0, w_season_prior = 0.5) {
  
  g <- games %>%
    mutate(
      goal_margin = home_goals - away_goals,
      season_end_year = if_else(year(date) >= current_end_year - 1, current_end_year, current_end_year - 1),
      # recency weighting
      age_days = as.numeric(difftime(max(date, na.rm = TRUE), date, units = "days")),
      w_time = exp(-lambda_decay * age_days),
      w_season = if_else(season_end_year == current_end_year, w_season_current, w_season_prior),
      weight = pmax(1e-4, w_time * w_season)
    )
  
  A <- model.matrix(~ 0 + home_team, data = g)
  D <- model.matrix(~ 0 + away_team, data = g)
  H <- matrix(1, nrow(g), 1); colnames(H) <- "home_ice"
  X <- cbind(H, A, D)
  y <- g$goal_margin
  w <- g$weight
  
  set.seed(42)
  cv <- cv.glmnet(X, y, alpha = 0, weights = w, nfolds = 10)
  fit <- glmnet(X, y, alpha = 0, lambda = cv$lambda.min, weights = w)
  
  beta <- as.numeric(coef(fit)); names(beta) <- rownames(coef(fit))
  home_ice <- unname(beta["home_ice"])
  attack   <- beta[grep("^home_team", names(beta))]
  defense  <- beta[grep("^away_team", names(beta))]
  names(attack)  <- sub("^home_team", "", names(attack))
  names(defense) <- sub("^away_team", "", names(defense))
  
  attack  <- attack  - mean(attack, na.rm = TRUE)
  defense <- defense - mean(defense, na.rm = TRUE)
  
  ratings <- tibble(
    team = union(names(attack), names(defense))
  ) %>%
    mutate(
      attack  = attack[team],
      defense = -defense[team],  # invert so bigger = better
      power   = 0.5 * attack + 0.5 * defense
    ) %>%
    arrange(desc(power))
  
  list(ratings = ratings, home_ice = home_ice, fit = fit)
}

srs <- fit_srs(games_all, current_end_year = 2026)
head(srs$ratings, 10)
srs$home_ice

#Calibrate ratings and win probability
cal_df <- games_all %>%
  mutate(
    home_win = as.integer(home_goals > away_goals),
    rd = srs$ratings$power[match(home_team, srs$ratings$team)] -
      srs$ratings$power[match(away_team, srs$ratings$team)]
  ) %>%
  filter(!is.na(rd))

glm_cal <- glm(home_win ~ rd, data = cal_df, family = binomial())

win_prob <- function(home, away) {
  rd <- srs$ratings$power[match(home, srs$ratings$team)] -
    srs$ratings$power[match(away, srs$ratings$team)]
  p <- plogis(coef(glm_cal)[1] + coef(glm_cal)[2] * rd)
  as.numeric(p)
}