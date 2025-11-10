#----------------- Load Libraries -------------------------------------
library(nflverse)
library(tidyverse)

#------------------ wrangle data --------------------------------------

schedules <- nflreadr::load_schedules() |> 
    filter(season <= 2024 & season >= 2018) |> 
    filter(game_type == 'REG') |> 
    mutate(
        home_team = nflreadr::clean_team_abbrs(home_team),
        away_team = nflreadr::clean_team_abbrs(away_team)
    )

pbp <- load_pbp(seasons = c(2018:2024))

pbp_reg <- pbp |> 
    filter(season_type == 'REG') |> 
    mutate(posteam = nflreadr::clean_team_abbrs(posteam))

player_stats <- load_player_stats(seasons = c(2018:2024)) |> 
    filter(season_type == 'REG')

injuries <- load_injuries(seasons = c(2018:2024))

offense_stats <- pbp_reg |> 
    filter(!is.na(posteam), !is.na(epa)) |> 
    group_by(game_id, season, week, posteam) |> 
    summarise(
        epa_offense = mean(epa, na.rm = TRUE),
        success_offense = mean(success, na.rm = TRUE),
        explosive_offense = mean(epa > 0.5, na.rm = TRUE)
    )

defense_stats <- pbp_reg |> 
    filter(!is.na(defteam), !is.na(epa)) |> 
    group_by(game_id, season, week, defteam) |> 
    summarise(
        epa_defense = mean(epa, na.rm = TRUE),
        success_defense = mean(success, na.rm = TRUE),
        explosive_defense = mean(epa > 0.5, na.rm = TRUE)
    )

offense_form <- offense_stats |> 
    arrange(posteam,season, week) |> 
    group_by(posteam,season) |> 
    mutate(
        epa_off_l5 = lag(slider::slide_dbl(epa_offense, mean, .before = 4, .complete = TRUE)),
        success_off_lf = lag(slider::slide_dbl(success_offense, mean, .before = 4, .complete = TRUE)),
        explosive_off_l5 = lag(slider::slide_dbl(explosive_offense,mean, .before = 4, .complete = TRUE))
    )

defense_form <- defense_stats |> 
    arrange(defteam, season, week) |> 
    group_by(defteam, season) |> 
    mutate(
        epa_def_l5 = lag(slider::slide_dbl(epa_defense, mean, .before = 4, .complete = TRUE)),
        success_def_l5 = lag(slider::slide_dbl(success_defense, mean, .before = 4, .complete = TRUE)),
        explosive_def_l5 = lag(slider::slide_dbl(explosive_defense,mean, .before = 4, .complete = TRUE))
    )

model_data <- schedules |> 
    left_join(
        offense_form |> 
            select(season, week, posteam, ends_with('_l5')) |>
            rename_with(\(x) paste0('home_', x), ends_with('_l5')),
        by = c('season', 'week', 'home_team' = 'posteam')
    ) |> 
    left_join(
        offense_form |> 
            select(season, week, posteam, ends_with('_l5')) |>
            rename_with(\(x) paste0('away_', x), ends_with('_l5')),
        by = c('season', 'week', 'away_team' = 'posteam')
    ) |> 
    left_join(
        defense_form |> 
            select(season, week, defteam, ends_with('_l5')) |>
            rename_with(\(x) paste0('home_', x), ends_with('_l5')),
        by = c('season', 'week', 'home_team' = 'defteam')
    ) |> 
    left_join(
        defense_form |> 
            select(season, week, defteam, ends_with('_l5')) |>
            rename_with(\(x) paste0('away_', x), ends_with('_l5')),
        by = c('season', 'week', 'away_team' = 'defteam')
    ) |> 
    mutate(
        actual_spread = result,
        beat_spread = case_when(
            result > spread_line ~ 'home_cover',
            result < spread_line ~ 'away_cover',
            TRUE ~ 'push'
        ),
        home_off_vs_away_def = home_epa_off_l5 - away_epa_def_l5,
        away_off_vs_home_def = away_epa_off_l5 - home_epa_def_l5,
        #gameday = as_date(gameday),
        #rest_days = gameday - lag(gameday)
        cover_margin = actual_spread - spread_line
    ) 

