### Economic Forecasting
###
### Problem Set 4

# Libraries
library(dplyr)
library(forecast)
library(astsa)
library(ggplot2)

# Problem 1

# AR(1) Monte Carlo simulation

R <- 1000 # number of runs

# Construct 1000 different estimates of the regression y_t = beta * x_t + u_t
# where x_t = phi_x * x_t-1 + epsilon_t and u_t = phi_u * u_t-1 = eta_t

set.seed(42)

beta <- 1
phi_x <- 0.5
phi_u <- 0.7

# Try a single simulation to see how it works

sim_phi_x <- arima.sim(n = 500, model = list( ar = c(phi_x)), n.start = 200)

sim_phi_u <- arima.sim(n = 500, model = list( ar = c(phi_u)), n.start = 200)

sim_static_reg <- (beta * sim_phi_x) + sim_phi_u

# Plot

ts.plot(sim_phi_x)
ts.plot(sim_phi_u)
ts.plot(sim_static_reg)

# Run simulation 1000 times, collect estimates for beta

betas <- list()

for(i in 1:R){
  
  # Step 1: Simulate regression model
  
  x <- arima.sim(n = 1000, model = list( ar = c(phi_x)), n.start = 200)
  
  u <- arima.sim(n = 1000, model = list( ar = c(phi_u)), n.start = 200)
  
  y <- (beta * x) + u
    
  
  # Step 2: Regress y on x alone
  model <- lm(y ~ 0 + x)
  
  # Step 3: Store regression coefficient in betas array
  
  betas[i] <- summary(model)$coefficient[1]
}

# Find estimated value of beta
beta_est <- mean(as.numeric(betas))


# Problem 2

# VAR for inflation with unemployment rate and federal funds rate

# Data






