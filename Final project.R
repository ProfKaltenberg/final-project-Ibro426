# setting my working directory
setwd("/Users/laylahamdeh/Documents/GitHub/assignment-three-update-Ibro426")

# installing everything i need
install.packages("tidyverse")
install.packages("stargazer")
install.packages("sandwich")
install.packages("lmtest")

# loading the libraries
library(tidyverse)
library(stargazer)
library(sandwich)
library(lmtest)

# loading in my dataset
df <- read.csv("ev_charging_dataset.csv")

# quick look at the data
head(df)

#  basic OLS — more than 3 variables
# added dcfast_share and pct_no_vehicle to strengthen the model
ols <- lm(chargers_per_100k ~ elec_price_cents_kwh + gas_price_per_gallon +
ln_median_income + pct_drive_alone + pct_bachelors +
dcfast_share + pct_no_vehicle, data = df)
summary(ols)

# 4. filtered dataset — only states with above average electricity prices
# seeing if the price effect is stronger when electricity is already expensive
df_highprice <- df %>% filter(elec_price_cents_kwh > mean(elec_price_cents_kwh))

ols2 <- lm(chargers_per_100k ~ elec_price_cents_kwh + gas_price_per_gallon +
ln_median_income + pct_drive_alone + pct_bachelors +
dcfast_share + pct_no_vehicle, data = df_highprice)
summary(ols2)

# preferred regression — state and year fixed effects
# state FE soaks up anything permanently different about each state
# year FE controls for national shocks like COVID or federal EV policy
df$state <- factor(df$state)
df$year <- factor(df$year)

ols3 <- lm(chargers_per_100k ~ elec_price_cents_kwh + gas_price_per_gallon +
ln_median_income + pct_drive_alone + pct_bachelors +
dcfast_share + pct_no_vehicle + factor(state) + factor(year), data = df)
summary(ols3)

# stargazer table — all three models side by side
stargazer(ols, ols2, ols3,
type = "text",
title = "EV Charging Infrastructure Regressions",
column.labels = c("OLS", "High Price States", "Fixed Effects"),
omit = c("state", "year"),
add.lines = list(c("State FE", "No", "No", "Yes"),
c("Year FE", "No", "No", "Yes")),
omit.stat = c("f", "ser"),
dep.var.labels = "Chargers per 100k People",
covariate.labels = c("Electricity Price (cents/kWh)", "Gas Price ($/gal)",
"Log Median Income", "Pct Drive Alone",
"Pct Bachelors Degree", "DC Fast Share",
"Pct No Vehicle"),
notes = "Model 2 filtered to states above mean electricity price",
out = "regression_table.html")