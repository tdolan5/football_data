library(tidymodels)


baseline_data <- model_data |> 
    filter(!is.na(home_epa_off_l5)) |> 
    select(season,week,game_id,home_team,away_team,
           spread_line,actual_spread,beat_spread,
           starts_with('home_'), starts_with('away_'))

train_data <- baseline_data |> filter(season <= 2023)
test_data <- baseline_data |> filter(season == 2024)


spread_recipe <- recipe(actual_spread ~ ., data = train_data) |> 
    step_rm(season, week, game_id, home_team, away_team, 
            spread_line, beat_spread, home_score, away_score,
            home_rest, away_rest,
            home_moneyline, away_moneyline, 
            home_spread_odds, away_spread_odds,
            home_qb_id, away_qb_id, home_qb_name, away_qb_name,
            home_coach, away_coach) |> 
    step_normalize(all_numeric_predictors())

spread_recipe <- recipe(actual_spread ~ 
                            home_epa_off_l5 + home_explosive_off_l5 + 
                            home_epa_def_l5 + home_explosive_def_l5 +
                            away_epa_off_l5 + away_explosive_off_l5 + 
                            away_epa_def_l5 + away_explosive_def_l5,
                        data = train_data) |>
    step_normalize(all_numeric_predictors())

lm_spec <- linear_reg() |> 
    set_engine('lm') |> 
    set_mode("regression")

spread_wf <- workflow() |> 
    add_recipe(spread_recipe) |> 
    add_model(lm_spec)

spread_fit <- spread_wf |> 
    fit(data = train_data)

spread_fit |> extract_fit_engine() |> summary()

# ------------------ predictions ---------------------------------------------
test_predictions <- test_data |>
    bind_cols(predict(spread_fit, new_data = test_data)) |>
    rename(predicted_spread = .pred)

# Quick look
test_predictions |>
    select(game_id, home_team, away_team, 
           spread_line, actual_spread, predicted_spread) |>
    head(10) |> View()

# ----------------- evaluations ----------------------------------------------

library(yardstick)

# Overall accuracy metrics
test_predictions |>
    filter(!is.na(predicted_spread)) |>
    metrics(truth = actual_spread, estimate = predicted_spread)

# Compare to Vegas baseline
test_predictions |>
    filter(!is.na(predicted_spread)) |>
    summarise(
        my_mae = mae_vec(truth = actual_spread, estimate = predicted_spread),
        vegas_mae = mae_vec(truth = actual_spread, estimate = spread_line),
        my_rmse = rmse_vec(truth = actual_spread, estimate = predicted_spread),
        vegas_rmse = rmse_vec(truth = actual_spread, estimate = spread_line)
    )

test_predictions |>
    filter(!is.na(predicted_spread)) |>
    mutate(
        # Calculate edge over Vegas
        my_edge = predicted_spread - spread_line,
        # Make picks when edge is strong enough
        my_pick = case_when(
            my_edge > 2 ~ "home",   # I think home covers by 2+ more than Vegas
            my_edge < -2 ~ "away",  # I think away covers by 2+ more than Vegas
            TRUE ~ "pass"           # Too close, don't bet
        ),
        # Who actually covered?
        actual_cover = if_else(actual_spread > spread_line, "home", "away"),
        # Was I right?
        correct = if_else(my_pick == "pass", NA, my_pick == actual_cover)
    ) |>
    filter(my_pick != "pass") |>
    summarise(
        games_bet = n(),
        wins = sum(correct, na.rm = TRUE),
        win_pct = mean(correct, na.rm = TRUE),
        breakeven_needed = 0.524  # 52.4% needed to profit with -110 odds
    )

# ------------------- xgboost -------------------------------------------------
library(xgboost)

# XGBoost model spec
xgb_spec_tuned <- boost_tree(
    trees = 100,           # Fewer trees (was 500)
    tree_depth = 3,        # Shallower trees (was 6)
    learn_rate = 0.05,     # Slightly higher learning rate
    min_n = 20,            # Minimum observations per leaf
    loss_reduction = 0.01  # Require improvement to split
) |>
    set_engine("xgboost") |>
    set_mode("regression")

# Refit
xgb_wf_tuned <- workflow() |>
    add_recipe(spread_recipe) |>
    add_model(xgb_spec_tuned)

xgb_fit_tuned <- xgb_wf_tuned |>
    fit(data = train_data)

# Test performance
test_data |>
    bind_cols(predict(xgb_fit_tuned, new_data = test_data)) |>
    rename(predicted_spread = .pred) |>
    summarise(
        xgb_mae = mae_vec(truth = actual_spread, estimate = predicted_spread),
        lm_mae = 10.0,  # Your linear model
        vegas_mae = mae_vec(truth = actual_spread, estimate = spread_line)
    )
