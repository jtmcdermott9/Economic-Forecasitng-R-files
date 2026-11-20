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


  
  