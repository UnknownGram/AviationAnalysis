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
  geom_point()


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

library(tidyverse)
library(tidymodels)

financials <- read.csv("/cloud/project/airline_financials.csv")

# Prior-year values, matched by year
prior <- financials %>%
  transmute(
    airline_name,
    year = year + 1,
    prev_income = operating_income_usd_bn,
    prev_passengers = passengers_carried_m
  )

model_data <- financials %>%
  left_join(prior, by = c("airline_name", "year")) %>%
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

# Drop 2010 (no prior year) and Riyadh Air 2023 (log of zero)
model_clean <- model_data %>%
  mutate(covid_year = as.integer(covid_year)) %>%
  filter(if_all(where(is.numeric), is.finite)) %>%
  drop_na()

time_metrics <- metric_set(rmse, rsq)

# 1. Airline split (80/20 by airline)
set.seed(42)
airline_split <- group_initial_split(model_clean, group = airline_name, prop = 0.8)
airline_train <- training(airline_split)
airline_test  <- testing(airline_split)

set.seed(42)
airline_cv <- group_vfold_cv(airline_train, group = airline_name, v = 5)

xgb_rec <- recipe(
  target ~ business_model + region + log_fleet + log_passengers +
    load_factor + prev_income + prev_passengers + covid_year,
  data = airline_train
) %>%
  step_dummy(all_nominal_predictors())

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
  tune_grid(resamples = airline_cv, grid = 30, metrics = time_metrics)

best_xgb <- select_best(xgb_res, metric = "rmse")

xgb_final <- xgb_wf %>%
  finalize_workflow(best_xgb) %>%
  last_fit(airline_split, metrics = time_metrics)

lm_final <- workflow() %>%
  add_recipe(xgb_rec) %>%
  add_model(linear_reg()) %>%
  last_fit(airline_split, metrics = time_metrics)

collect_metrics(xgb_final)
collect_metrics(lm_final)

# 2. Delta chart from the 80/20 models
xgb_fitted_wf <- extract_workflow(xgb_final)
lm_fitted_wf  <- extract_workflow(lm_final)

delta_2010_2026 <- model_data %>%
  filter(airline_name == "Delta Air Lines", year >= 2010, year <= 2026) %>%
  mutate(covid_year = as.integer(covid_year)) %>%
  arrange(year)

delta_predictable <- delta_2010_2026 %>%
  filter(
    if_all(
      c(log_fleet, log_passengers, load_factor, prev_income, prev_passengers, covid_year),
      ~ is.finite(.x) & !is.na(.x)
    )
  )

delta_preds <- delta_predictable %>%
  mutate(
    `XGBoost Predicted` = predict(xgb_fitted_wf, new_data = delta_predictable)$.pred,
    `Linear Regression Predicted` = predict(lm_fitted_wf, new_data = delta_predictable)$.pred
  ) %>%
  select(year, `XGBoost Predicted`, `Linear Regression Predicted`)

# Check this: "Training Airline" means the chart shows fitted values, not test predictions
delta_split_group <- if ("Delta Air Lines" %in% airline_test$airline_name) {
  "Held-out Test Airline"
} else {
  "Training Airline"
}

delta_line_df <- financials %>%
  filter(airline_name == "Delta Air Lines", year >= 2010, year <= 2026) %>%
  select(year, Actual = operating_income_usd_bn) %>%
  left_join(delta_preds, by = "year") %>%
  pivot_longer(
    cols = c(Actual, `XGBoost Predicted`, `Linear Regression Predicted`),
    names_to = "series",
    values_to = "operating_income_usd_bn"
  )

ggplot(
  delta_line_df,
  aes(x = year, y = operating_income_usd_bn, color = series, linetype = series)
) +
  geom_line(linewidth = 1.1, na.rm = TRUE) +
  geom_point(size = 2, na.rm = TRUE) +
  scale_x_continuous(breaks = seq(2010, 2026, by = 2)) +
  scale_color_manual(
    values = c(
      "Actual" = "#111827",
      "XGBoost Predicted" = "#2563EB",
      "Linear Regression Predicted" = "#D97706"
    )
  ) +
  scale_linetype_manual(
    values = c(
      "Actual" = "solid",
      "XGBoost Predicted" = "dashed",
      "Linear Regression Predicted" = "dotted"
    )
  ) +
  labs(
    title = "Delta Air Lines Operating Income With 80/20 Models",
    x = "Year",
    y = "Operating Income (USD Billions)",
    color = NULL,
    linetype = NULL
  ) +
  theme_minimal(base_size = 12) +
  theme(legend.position = "top")

# 3. Time split with COVID years
train_t <- model_clean %>% filter(year <= 2022)
test_t  <- model_clean %>% filter(year >= 2023)

set.seed(42)
train_cv_t <- group_vfold_cv(train_t, group = airline_name, v = 5)

time_rec <- recipe(
  target ~ business_model + region + log_fleet + log_passengers +
    load_factor + prev_income + prev_passengers + covid_year,
  data = train_t
) %>%
  step_dummy(all_nominal_predictors())

xgb_wf_t <- workflow() %>%
  add_recipe(time_rec) %>%
  add_model(xgb_spec)

set.seed(42)
xgb_res_t <- xgb_wf_t %>%
  tune_grid(resamples = train_cv_t, grid = 30, metrics = time_metrics)

best_xgb_t <- select_best(xgb_res_t, metric = "rmse")

xgb_fit_t <- xgb_wf_t %>%
  finalize_workflow(best_xgb_t) %>%
  fit(train_t)

xgb_test_t <- test_t %>%
  mutate(.pred = predict(xgb_fit_t, test_t)$.pred)

time_metrics(xgb_test_t, truth = target, estimate = .pred)

lm_fit_t <- workflow() %>%
  add_recipe(time_rec) %>%
  add_model(linear_reg()) %>%
  fit(train_t)

lm_test_t <- test_t %>%
  mutate(.pred = predict(lm_fit_t, test_t)$.pred)

time_metrics(lm_test_t, truth = target, estimate = .pred)