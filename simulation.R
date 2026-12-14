library(tidyverse)
library(readxl)
library(fixest)
library(survey)

# this is the same function as in election_sim.R but i put it alone for cleanliness

#' @param reg_model     fixest model
#' @param past_data     panel used for prediction (needs State, Year columns)
#' @param n_sim         number of draws
#' @param treatment_var name of the coefficient/variable being shifted
#' @param treatment     amount added to treatment_var (same units as the variable)
simulate_to <- function(reg_model, past_data, n_sim, treatment_var, treatment) {
  
  var_coef <- coef(reg_model)[treatment_var]
  sd_coef  <- sqrt(vcov(reg_model)[treatment_var, treatment_var])
  
  new_data <- past_data
  new_data[[treatment_var]] <- new_data[[treatment_var]] + treatment
  
  prediction <- predict(reg_model, newdata = new_data)
  
  simulations <- replicate(n_sim, {
    random <- rnorm(1, mean = var_coef, sd = sd_coef)
    prediction + (random - var_coef) * new_data[[treatment_var]]
  })
  
  rownames(simulations) <- paste(past_data$State, past_data$Year, sep = "_")
  colnames(simulations) <- paste0("Simulation_", 1:ncol(simulations))
  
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



