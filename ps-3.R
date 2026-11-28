### Economic Forecasting
###
### Problem Set 3

# Libraries

library(tidyverse)
library(forecast)
install.packages("devtools")
library(devtools)
pak::pak("TanjaZahn/ACFbands")
library(ACFbands)
library(fpp3)
data("aus_production")
library(tseries)


# Problem 1

# Data - use US CPI Data from FRED (series CPIAUCSL)
# available at  https://fred.stlouisfed.org/series/CPIAUCSL

df_inf <- readxl::read_excel("Data/CPIAUCSL.xlsx", sheet = "Monthly") %>%
  rename(date = observation_date, CPI = CPIAUCSL) %>%
  mutate(date = as.Date(date)) %>%
  arrange(date) %>%
  filter(date <= as.Date("2026-09-01")) %>%
  mutate(
    logCPI = log(CPI),
    inf = 100 * (logCPI - dplyr::lag(logCPI))
  ) %>%
  na.omit()

# (a) - Plot the series in ln(CPI_t) and its sample ACF up to lag m = 20

# Inflation over Time

plot(df_inf$date, df_inf$logCPI, col = "blue", pch = 19, xlab = "Date", ylab = "Inflation Rate",
     main = "US Inflation over Time")

# ACF with lag m = 20

m <- 20

stats::acf(df_inf$logCPI, lag.max = m)
stats::acf(df_inf$inf, lag.max = m)

# The plots suggest strong serial autocorrelation. The horizontal bands 

# (b)
alpha <- 0.05
 
acf_sigbands(df_inf$inf, H = m, alpha = alpha)

# Problem 3 - Australian Electricity Production Data

# (a) - Plot the series

# Create df with Quarter and Electricity Production columns only

df_aus_electricity <- aus_production %>%
  select("Quarter", "Electricity") %>%
  drop_na()

y_electricity <- ts(df_aus_electricity$Electricity, start = c(1956, 1), frequency = 4)

plot(y_electricity, ylab = "Electricity Output", main = "Australia Electricity Output over Time")

# Trend: the long term trend shows electricity prodution increasing
# Seasonal pattern: there is a cyclical increase and decrease in production that
# appears to concide with individual years. Guess: it is due to seasonal variation
# in electricity demand.

# (b) - Plot ACF of level series, first-differenced series, and seasonally-differenced

acf(y_electricity) # ACF level

y_fd <- y_electricity - stats::lag(y_electricity) # calculate first-difference

acf(y_fd) # ACF first-difference

y_sd <- y_electricity - stats::lag(y_electricity, 4)

acf(y_sd)

# (c) Apply an ADF and KPSS test to each series

# ADF - Augmented Dicky-Fuller test
# H0: Series has unit root -> is NOT stationary
# H1: Series does NOT have unit root -> is stationary

adf.test(y_electricity)

adf.test(y_fd)

adf.test(y_sd)

plot(y_fd)
plot(y_sd)

# KPSS - Kwiatkowski, Phillips, Schmidt, and Schin test
# H0: Series does NOT have unit root -> is stationary
# H1: Series does have unit root -> is NOT stationary

kpss.test(y_electricity)

kpss.test(y_fd)

kpss.test(y_sd)

  