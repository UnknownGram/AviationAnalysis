library("tidymodels")
library("tidyverse")
library("ranger")


orders <- read_csv("fleet_orders.csv")

glimpse(orders)

#EDA
orders |>
  count(manufacturer)

orders |>
  count(manufacturer, aircraft_family)


#making summary of net order by manufacturers
orders |>
  group_by(manufacturer) |>
  summarize(
    avgOrders = mean(orders_net),
    minOrders = min(orders_net),
    maxOrders = max(orders_net),
    negativeYears = sum(orders_net < 0)
  )

orders |>
  filter(orders_net < 0)

#creating a negative net orders variable
orders <- orders |>
  mutate(negativeOrders = factor(if_else(orders_net < 0, "Yes", "No"),
      levels = c("Yes", "No")))  
  
orders |>
  count(manufacturer, negativeOrders)
  
#graph for net orders over time by manufacturer
orders |>
  filter(manufacturer == "Boeing" |
           manufacturer == "Airbus" |
           manufacturer == "COMAC") |>
  ggplot(aes(x = year, y = orders_net,
             color = manufacturer)) + geom_line() + geom_point() +
  geom_hline(yintercept = 0, linetype = "dashed") +
  labs(title = "Net Aircraft Orders by Manufacturer", x = "Year",
    y = "Net Orders",color = "Manufacturer")
  
#graph for net orders by aircraft family
orders |>
  filter(manufacturer == "Boeing" |
           manufacturer == "Airbus" |
           manufacturer == "COMAC") |>
  ggplot(aes(x = year, y = orders_net,
             color = aircraft_family)) + geom_line() + geom_point() +
  geom_hline(yintercept = 0, linetype = "dashed") + facet_wrap(~ manufacturer, scales = "free_y") +
  labs(title = "Net Orders by Aircraft Family", x = "Year", y = "Net Orders",
    color = "Aircraft Family")

#graph to compare negative and nonnegative order years

orders |>
  filter(manufacturer == "Boeing" |
          manufacturer == "Airbus" |
           manufacturer == "COMAC") |>
  ggplot(aes(x = manufacturer, fill = negativeOrders)) +
  geom_bar(position = "dodge") +
  labs( title = "Years with Negative or Nonnegative Net Orders by Manufacturer", x = "Manufacturer",
    y = "Number of Years", fill = "Negative Net Orders")

rfData <- orders |>
  filter(manufacturer == "Boeing" |
           manufacturer == "Airbus" |
           manufacturer == "COMAC") |>
  select(negativeOrders,year,manufacturer,aircraft_family,orders_gross,
    deliveries,backlog_end_of_year,is_widebody,is_narrowbody,is_regional) |>
  drop_na()

rfData |>
  count(negativeOrders)

set.seed(123)

split <- initial_split(
  rfData, prop = 0.8, strata = negativeOrders)

training <- training(split)
testing <- testing(split)

training |>
  count(negativeOrders)
testing |>
  count(negativeOrders)  

rfModel <- rand_forest() |>
  set_engine("ranger") |>
  set_mode("classification")

rfRecipe <- recipe(negativeOrders ~ ., training)


rfWf <- workflow() |>
  add_model(rfModel) |>
  add_recipe(rfRecipe)

rfFit <- rfWf |>
  fit(training)

testing$pred <- predict(rfFit, testing)$.pred_class


testing |>
  metrics(negativeOrders, pred)

#Give an accuracy score of 93.8 % and a kap score of 0
#The model does no better than guessing and makes sense because 
#there only being 2 negative years in the whole dataset

conf_mat(
  testing,
  truth = negativeOrders,
  estimate = pred)



#making second random forest model based off of years when a plane
#manufacturer gets fewer new net orders than the planes it delivers

orders <- orders |>
  mutate(riskYear = factor(if_else(orders_net < deliveries, "Yes", "No"),
     levels = c("Yes", "No")))

orders |>
  filter(manufacturer == "Boeing" |
           manufacturer == "Airbus" |
           manufacturer == "COMAC") |>
  count(manufacturer, riskYear)

orders |>
  filter(manufacturer == "Boeing" |
           manufacturer == "Airbus" |
           manufacturer == "COMAC") |>
  ggplot(aes(x = manufacturer, fill = riskYear)) +
  geom_bar(position = "dodge") +
  labs(title = "Net Orders Below Deliveries by Manufacturer",
       x = "Aircraft Manufacturer", y = "Number of Years", fill = "Risk Year")

#use lag for predictors to be from previous year and model doesnt see
#answers
rfData2 <- orders |>
  filter(manufacturer == "Boeing" |
           manufacturer == "Airbus" |
           manufacturer == "COMAC") |>
  filter(year <= 2026) |>
  group_by(manufacturer, aircraft_family) |>
  arrange(year, .by_group = TRUE) |>
  mutate(Net = lag(orders_net), Deliveries = lag(deliveries),
        Backlog = lag(backlog_end_of_year), 
        orderRatio = lag(orders_net / pmax(deliveries, 1))) |>
  ungroup() |>
  select(year,riskYear, manufacturer, aircraft_family, is_widebody,
        Net, Deliveries, Backlog, orderRatio ) |>
  drop_na()


rfData2 |>
  count(riskYear)
set.seed(123)

training2 <- rfData2 |>
  filter(year <= 2019) |>
  select(-year)

testing2 <- rfData2 |>
  filter(year >= 2020)

training2 |>
  count(riskYear)
testing2 |>
  count(riskYear)

rfModel2 <- rand_forest() |>
  set_engine("ranger", importance = "impurity") |>
  set_mode("classification")

rfRecipe2 <- recipe(riskYear ~ ., training2)

rfWf2 <- workflow() |>
  add_model(rfModel2) |>
  add_recipe(rfRecipe2)

rfFit2 <- rfWf2 |>
  fit(training2)

testing2$pred <- predict(rfFit2, testing2)$.pred_class

testing2 |>
  metrics(riskYear, pred)

conf_mat(
  testing2,
  truth = riskYear,
  estimate = pred)


rfFit2 |>
 extract_fit_engine() |>
  pluck("variable.importance") |>
  sort(decreasing = TRUE)


