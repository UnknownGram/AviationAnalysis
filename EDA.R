#install.packages("tidyverse")
library("tidyverse")

financials <- read.csv("airline_financials.csv")
theme_set(theme_bw())

financials |> 
  ggplot(aes(x = year, y = operating_income_usd_bn, color = airline_name)) + 
  geom_line() +
  geom_point() + labs(x="Year", y="Operating Income (USD in Billions)", 
                      color="Airline", title="Airline Income (2010-2025)")

financials <- financials |> 
  drop_na() |> 
  group_by(year) |> 
  mutate("Avg_Income" = mean(operating_income_usd_bn)) |> 
  ungroup()

financials |> 
  ggplot(aes(x=year)) + geom_line(aes(y=operating_income_usd_bn, group=airline_name), color="grey", alpha=0.7) + 
  geom_line(aes(y=Avg_Income), color="red") + 
  geom_point(data= data.frame(year=2019, Avg_Income=1.095), aes(y=Avg_Income), color="red", size=2) +
  geom_text(data= data.frame(year=2019, Avg_Income=1.095), aes(y=Avg_Income, label=Avg_Income), nudge_y=0.5) + 
  geom_point(data= data.frame(year=2020, Avg_Income=-2.47), aes(y=Avg_Income), color="red", size=2) +
  geom_text(data= data.frame(year=2020, Avg_Income=-2.47), aes(y=Avg_Income, label=Avg_Income), nudge_y=-0.5) +
  labs(x="Year", y="Operating Income (USD in Billions)", title="Average Airline Income (2010-2025)")

financials |>
  filter(airline_name != "Riyadh Air") |> 
  group_by(airline_name) |>
  mutate(`2019_Income` = operating_income_usd_bn[year == 2019][1]) |>
  filter(year > 2019, operating_income_usd_bn >= `2019_Income`) |>
  arrange(year) |>
  slice(1) |> 
  ungroup() |> 
  ggplot(aes(year)) + geom_bar() + labs(x="Recovery Year", y="Count", title="Recovery Year Count by Airline")


financials |> 
  group_by(airline_name) |> 
  arrange(desc(operating_income_usd_bn)) |> 
  slice(1) |> 
  ungroup() |> 
  ggplot(aes(factor(year))) + geom_bar() + labs(x="Peak Income Year", y="Count", title="Peak Income Year by Airline") +
  scale_y_continuous(breaks=seq(0,10,by=2))

#Region----------------

financials |> 
  group_by(region, year) |> 
  mutate(reg_total = sum(operating_income_usd_bn)) |> 
  ungroup() |> 
  ggplot(aes(x = year, y = reg_total, color = region)) + 
  geom_line() +
  geom_point() + labs(x="Year", y="Total Operating Income (USD in Billions)", 
                      color="Region", title="Income by Region (2010-2025)")

financials |>
  filter(airline_name != "Riyadh Air") |> 
  group_by(region, year) |>
  mutate(reg_total = sum(operating_income_usd_bn)) |> 
  ungroup() |> 
  group_by(region) |> 
  mutate(`2019_Income` = reg_total[year == 2019][1]) |>
  filter(year > 2019, reg_total >= `2019_Income`) |>
  arrange(year) |>
  slice(1) |> 
  ungroup() |> 
  select(Recovery_Year=year, region, Income = operating_income_usd_bn)

financials |> 
  group_by(region, year) |>
  mutate(reg_total = sum(operating_income_usd_bn)) |> 
  ungroup() |> 
  group_by(region) |> 
  arrange(desc(operating_income_usd_bn)) |> 
  slice(1) |> 
  ungroup() |> 
  arrange(year) |> 
  select(Peak_Year=year, region, Income = operating_income_usd_bn)

#Business Model-----------

financials |> 
  group_by(business_model, year) |> 
  mutate(mod_total = sum(operating_income_usd_bn)) |> 
  ungroup() |> 
  ggplot(aes(x = year, y = mod_total, color = business_model)) + 
  geom_line() +
  geom_point() + labs(x="Year", y="Total Operating Income (USD in Billions)", 
                      color="Business Model", title="Income by Business Model (2010-2025)")

financials |>
  filter(airline_name != "Riyadh Air") |> 
  group_by(business_model, year) |>
  mutate(mod_total = sum(operating_income_usd_bn)) |> 
  ungroup() |> 
  group_by(business_model) |> 
  mutate(`2019_Income` = mod_total[year == 2019][1]) |>
  filter(year > 2019, mod_total >= `2019_Income`) |>
  arrange(year) |>
  slice(1) |> 
  ungroup() |> 
  select(Recovery_Year=year, business_model, Income = operating_income_usd_bn)

financials |> 
  group_by(business_model, year) |>
  mutate(mod_total = sum(operating_income_usd_bn)) |> 
  ungroup() |> 
  group_by(business_model) |> 
  arrange(desc(operating_income_usd_bn)) |> 
  slice(1) |> 
  ungroup() |> 
  arrange(year) |> 
  select(Peak_Year=year, business_model, Income = operating_income_usd_bn)

#Region and Business Model

financials |> 
  group_by(region, year, business_model) |> 
  mutate(reg_total = sum(operating_income_usd_bn)) |> 
  ungroup() |> 
  ggplot(aes(x = year, y = reg_total, color = business_model)) +
  geom_line() + geom_point() +
  facet_wrap(~region) +
  labs(
    x = "Year",
    y = "Operating Income (USD in Billions)",
    color = "Business Model",
    title = "Business Model Income by Region (2010-2025)"
  )