library(tidyverse)
library(readxl)
library(fixest)
library(survey)


# this is the same function as in election_sim.R but i put it alone for cleanliness

# ideas:
# modular: pick which parameters (race etc) 
# pick what number of states you are looking at/threshold for a good/bad state
# simulate a fake state and test it on the different COVI scores?


#' @param reg_model model
#' @param past_data panel used for prediction
#' @param n_sim number of simulations to run
#' @param treatment_var name of the variable being treated
#' @param treatment amount added to treatment_var (same units as the variable)
simulate_to <- function(reg_model, past_data, n_sim, treatment_var, treatment) {
  # extract treatment coefficient and its standard error
  var_coef <- coef(reg_model)[treatment_var]
  sd_coef  <- sqrt(vcov(reg_model)[treatment_var, treatment_var])
  
  # creates data set with modified treatment variable
  new_data <- past_data
  new_data[[treatment_var]] <- new_data[[treatment_var]] + treatment
  
  # predicts impact on outcome variable
  prediction <- predict(reg_model, newdata = new_data)
  
  # run simulation
  simulations <- replicate(n_sim, {
    random <- rnorm(1, mean = var_coef, sd = sd_coef) # draws a random treatment coefficient
    prediction + (random - var_coef) * new_data[[treatment_var]] # adjusts the predicted turnout
  })
  
  # label results
  rownames(simulations) <- paste(past_data$State, past_data$Year, sep = "_")
  colnames(simulations) <- paste0("Simulation_", 1:ncol(simulations))
  
  # summarize results
  turnout_summary <- data.frame(
    state = past_data$State,
    year = past_data$Year,
    mean_turnout = rowMeans(simulations),
    sd_turnout = apply(simulations, 1, sd),
    lower_CI = apply(simulations, 1, quantile, 0.025),
    upper_CI = apply(simulations, 1, quantile, 0.975))
  
  list(simulations = simulations, turnout_summary = turnout_summary)
}


# model <- feols(Turnout ~ COVI | State + Year, 
#                data = turnout, vcov = ~State)
# m1 <- feols(Turnout ~ COVI | State + Year,
#             data = turnout, weights = ~VEP, cluster = ~State)
# m_reg  <- feols(Registration ~ COVI | State + Year, 
#                 data = turnout, weights = ~VEP, cluster = ~State)
# m_cond <- feols(cond_turnout ~ COVI | State + Year, 
#                 data = turnout, weights = ~VEP, cluster = ~State)
# m_full <- feols(Turnout ~ COVI + reg_rate | State + Year, 
#                                 data = turnout, weights = ~VEP, cluster = ~State)
# 
# m_base <- feols(Turnout ~ COVI | State + Year, 
#                 data = turnout_full, weights = ~VEP,cluster = ~State)
# m_demo1 <- feols(Turnout ~ COVI + black + female | State + Year,
#                  data = turnout_full, weights = ~VEP, cluster = ~State)
# m_demo2 <- feols(Turnout ~ COVI + black + female + college + employed | State + Year,
#                  data = turnout_full, weights = ~VEP, cluster = ~State)



