library("tidyverse")
install.packages("tidymodels")
library("tidymodels")

financials = read.csv("/cloud/project/airline_financials.csv")
financials


Delta <- financials |> filter(airline_name == "Delta Air Lines")
Delta |> 
  ggplot(aes(x = year, y = operating_income_usd_bn)) + 
  geom_line()

financials |> 
  ggplot(aes(x = year, y = operating_income_usd_bn, color = airline_name)) + 
  geom_line() +
  geom_point() # Optional: makes individual years easier to read


# EDA

# 1. Check for duplicates in airline-names and code
financials |> distinct(airline_name, iata_code) |> count(airline_name) |> filter(n > 1)  # same name, two codes
financials |> distinct(airline_name, iata_code) |> count(iata_code) |> filter(n > 1)     # same code, two names
n_distinct(financials$airline_name)  # should be 30

# 2. Check for duplicate airline-years
financials |> count(airline_name, year) |> filter(n > 1)

# 3. Build the full grid and find the absent rows
all_rows <- expand_grid(
  airline_name = unique(financials$airline_name),
  year = 2010:2026
)

missing_rows <- anti_join(all_rows, financials, by = c("airline_name", "year")) |>
  arrange(airline_name, year)

missing_rows
nrow(missing_rows)  # should be 13 if the file is 510 rows minus 497

# 1 = present, 0 = missing, one row per airline
missingData <- financials |>
  count(airline_name, year) |>
  pivot_wider(names_from = year, values_from = n, values_fill = 0)

print(missingData)
# I found that Riyadh Air is missing 13 data/years because Riyadh Air was created in 2023


# NEXT getting features: 

# I will be doing the log cause the data is heavily skewed

# Prior-year values, matched by year rather than row position
prior <- financials |>
  transmute(
    airline_name,
    year = year + 1,
    prev_income = operating_income_usd_bn,
    prev_passengers = passengers_carried_m
  )

model_data <- financials |>
  left_join(prior, by = c("airline_name", "year")) |>
  transmute(
    airline_name,
    year,
    target = operating_income_usd_bn,        
    business_model = factor(business_model),
    region = factor(region),
    log_fleet = log(fleet_size_est),
    log_passengers = log(passengers_carried_m),
    load_factor = load_factor_pct,
    prev_income,
    prev_passengers,
    covid_year = year %in% 2020:2021
  )

# NEED TO FIX. Riyadh Air Shows -INF because it was created in 2023.
model_data |> filter(if_any(everything(), is.na))


# Modeling

install.packages("tidymodels")
install.packages("car")
library(tidymodels)  # rsample, recipes, parsnip, yardstick
library(car)         # vif()

model_clean <- model_data |>
  mutate(covid_year = as.integer(covid_year)) |>
  filter(if_all(where(is.numeric), is.finite)) |>
  drop_na()

nrow(model_clean)  # check how many rows survive

# Five folds, each airline in exactly one fold
set.seed(42)
folds <- group_vfold_cv(model_clean, group = airline_name, v = 5)

lm_recipe <- recipe(
  target ~ business_model + region + log_fleet + log_passengers +
    load_factor + prev_income + prev_passengers + covid_year,
  data = model_clean
) |>
  step_dummy(all_nominal_predictors())

lm_wf <- workflow() |>
  add_recipe(lm_recipe) |>
  add_model(linear_reg() |> set_engine("lm"))

lm_res <- fit_resamples(
  lm_wf, folds,
  metrics = metric_set(rmse, rsq)
)

collect_metrics(lm_res)

# Collinearity check on the full data
lm_fit <- lm(
  target ~ business_model + region + log_fleet + log_passengers +
    load_factor + prev_income + prev_passengers + covid_year,
  data = model_clean
)
vif(lm_fit)  # values above about 5 to 10 mean the predictor is redundant

# Same model without 2020-2021, to see how much COVID drives the fit
model_clean |>
  filter(covid_year == 0) |>
  lm(formula(lm_fit), data = _) |>
  summary()

# Create the original model
lm_full <- lm(
  target ~ business_model + region +
    log_fleet + log_passengers +
    load_factor + prev_income +
    prev_passengers + covid_year,
  data = model_clean
)

# Model A: Remove passenger volume
lm_fleet <- lm(
  target ~ business_model + region +
    log_fleet +
    load_factor + prev_income +
    prev_passengers + covid_year,
  data = model_clean
)

# Model B: Remove fleet size
lm_passengers <- lm(
  target ~ business_model + region +
    log_passengers +
    load_factor + prev_income +
    prev_passengers + covid_year,
  data = model_clean
)

library(car)

vif(lm_full)
vif(lm_fleet)
vif(lm_passengers)

summary(lm_full)
summary(lm_fleet)
summary(lm_passengers)

# Original model recipe
recipe_full <- recipe(
  target ~ business_model + region +
    log_fleet + log_passengers +
    load_factor + prev_income +
    prev_passengers + covid_year,
  data = model_clean
) |>
  step_dummy(all_nominal_predictors())

# Fleet-only recipe
recipe_fleet <- recipe(
  target ~ business_model + region +
    log_fleet +
    load_factor + prev_income +
    prev_passengers + covid_year,
  data = model_clean
) |>
  step_dummy(all_nominal_predictors())

# Passenger-only recipe
recipe_passengers <- recipe(
  target ~ business_model + region +
    log_passengers +
    load_factor + prev_income +
    prev_passengers + covid_year,
  data = model_clean
) |>
  step_dummy(all_nominal_predictors())

wf_full <- workflow() |>
  add_recipe(recipe_full) |>
  add_model(linear_reg() |> set_engine("lm"))

wf_fleet <- workflow() |>
  add_recipe(recipe_fleet) |>
  add_model(linear_reg() |> set_engine("lm"))

wf_passengers <- workflow() |>
  add_recipe(recipe_passengers) |>
  add_model(linear_reg() |> set_engine("lm"))

set.seed(42)

res_full <- fit_resamples(
  wf_full, folds,
  metrics = metric_set(rmse, rsq)
)

res_fleet <- fit_resamples(
  wf_fleet, folds,
  metrics = metric_set(rmse, rsq)
)

res_passengers <- fit_resamples(
  wf_passengers, folds,
  metrics = metric_set(rmse, rsq)
)

comparison <- bind_rows(
  collect_metrics(res_full) |>
    mutate(model = "Full Model"),
  
  collect_metrics(res_fleet) |>
    mutate(model = "Fleet Only"),
  
  collect_metrics(res_passengers) |>
    mutate(model = "Passengers Only")
) |>
  select(model, .metric, mean, std_err) |>
  pivot_wider(
    names_from = .metric,
    values_from = c(mean, std_err)
  )

comparison


# MODELING WITH XGBOOST

# 1. Split whole airlines into train and test (80/20)
set.seed(42)
airline_split <- group_initial_split(model_clean, group = airline_name, prop = 0.8)
airline_train <- training(airline_split)
airline_test  <- testing(airline_split)

# 2. Cross-validation on the training airlines only
airline_cv <- group_vfold_cv(airline_train, group = airline_name, v = 5)

# 3. Recipe
xgb_rec <- recipe(
  target ~ business_model + region + log_fleet + log_passengers +
    load_factor + prev_income + prev_passengers + covid_year,
  data = airline_train
) %>%
  step_dummy(all_nominal_predictors())

# 5. Tuned XGBoost, tuned only on the training airlines
xgb_spec <- boost_tree(
  mode = "regression",
  trees = tune(),
  tree_depth = tune(),
  learn_rate = tune(),
  min_n = tune(),
  sample_size = tune()
) %>%
  set_engine("xgboost")

xgb_wf <- workflow() %>%
  add_recipe(xgb_rec) %>%
  add_model(xgb_spec)

set.seed(42)
xgb_res <- xgb_wf %>%
  tune_grid(resamples = airline_cv, grid = 30, metrics = metric_set(rmse, rsq))

show_best(xgb_res, metric = "rmse")
best_xgb <- select_best(xgb_res, metric = "rmse")

# 6. Final test score on the held-out airlines
xgb_final <- xgb_wf %>%
  finalize_workflow(best_xgb) %>%
  last_fit(airline_split, metrics = metric_set(rmse, rsq))

collect_metrics(xgb_final)

# 7. Linear baseline on the same split, for a fair comparison
lm_final <- workflow() %>%
  add_recipe(xgb_rec) %>%
  add_model(linear_reg()) %>%
  last_fit(airline_split, metrics = metric_set(rmse, rsq))

collect_metrics(lm_final)

# R Square for Xgboost is 84.3% while R Square for linear Regression is 73.9%


# New Stuff
# MODELING WITH XGBOOST AND LINEAR REGRESSION: TIME SPLIT (DROPPING COVID YEARS)

# 1. Split by time: train on 2010-2022 excluding 2020-2021, test on 2023-2026
train_t_nocovid <- model_clean |> filter(year <= 2022, covid_year == 0)
test_t_nocovid  <- model_clean |> filter(year >= 2023)

nrow(train_t_nocovid)  # check row counts before fitting
nrow(test_t_nocovid)

# 2. Cross-validation on the non-COVID training years only, grouped by airline
set.seed(42)
train_cv_nocovid <- group_vfold_cv(train_t_nocovid, group = airline_name, v = 5)

# 3. Recipe (drop covid_year since training rows exclude 2020-2021)
time_rec_nocovid <- recipe(
  target ~ business_model + region + log_fleet + log_passengers +
    load_factor + prev_income + prev_passengers,
  data = train_t_nocovid
) |>
  step_dummy(all_nominal_predictors())

time_metrics <- metric_set(rmse, rsq)

# 4. Tuned XGBoost, tuned only on the non-COVID training years
xgb_spec_nocovid <- boost_tree(
  mode = "regression",
  trees = tune(),
  tree_depth = tune(),
  learn_rate = tune(),
  min_n = tune(),
  sample_size = tune()
) |>
  set_engine("xgboost")

xgb_wf_nocovid <- workflow() |>
  add_recipe(time_rec_nocovid) |>
  add_model(xgb_spec_nocovid)

set.seed(42)
xgb_res_nocovid <- xgb_wf_nocovid |>
  tune_grid(resamples = train_cv_nocovid, grid = 30, metrics = time_metrics)

show_best(xgb_res_nocovid, metric = "rmse")
best_xgb_nocovid <- select_best(xgb_res_nocovid, metric = "rmse")

# 5. Fit the tuned XGBoost on non-COVID 2010-2022, score on 2023-2026
xgb_final_fit_nocovid <- xgb_wf_nocovid |>
  finalize_workflow(best_xgb_nocovid) |>
  fit(train_t_nocovid)

xgb_test_nocovid <- test_t_nocovid |>
  mutate(.pred = predict(xgb_final_fit_nocovid, test_t_nocovid)$.pred)

time_metrics(xgb_test_nocovid, truth = target, estimate = .pred)

# 6. Linear regression on the same non-COVID time split, for comparison
lm_time_fit_nocovid <- workflow() |>
  add_recipe(time_rec_nocovid) |>
  add_model(linear_reg()) |>
  fit(train_t_nocovid)

lm_test_nocovid <- test_t_nocovid |>
  mutate(.pred = predict(lm_time_fit_nocovid, test_t_nocovid)$.pred)

time_metrics(lm_test_nocovid, truth = target, estimate = .pred)