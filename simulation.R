library(tidyverse)
library(readxl)
library(fixest)
library(survey)

# ideas:
# modular: pick which parameters (race etc) 
# pick what number of states you are looking at/threshold for a good/bad state
# simulate a fake state and test it on the different COVI scores?


#' @param reg_model model
#' @param past_data panel used for prediction
#' @param n_sim number of simulations to run
#' @param treatment_var name of the variable being treated
#' @param treatment amount added to treatment_var (same units as the variable)
simulate_to <- function(reg_model, past_data, n_sim, treatment_var, treatment, 
                        state1 = NULL, year1 = NULL) {
  
  ## check if given treatment_var is in dataset
  if(!treatment_var %in% names(past_data)){
    stop("This variable does not exist in the dataset.")
  }
  ## specify state of interest
  if (!is.null(state1)) {
    past_data <- past_data %>%
      filter(State %in% state1)
  }
  ## specify year of interest
  if (!is.null(year1)) {
    past_data <- past_data %>%
      filter(Year %in% year1)
  }
  
  ## check if data for state/year specification exist
  if (nrow(past_data) == 0) {
    stop("No observations match the chosen state and year.")
  }
  
  ## WRITE EXPECT EQUAL TEST TO CHECK IF # OF YEARS FOR EACH STATE MATCH ##
  
  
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
  
  ###################################
  ###################################
  
  ## merge simplified original and simulated turnout data
  turnout_simple <- turnout_summary %>%
    select(c(state, year, mean_turnout))
  
  past_data_simple <- past_data %>%
    select(c(State, Year, Turnout)) %>%
    rename(state = State,
           year = Year)
  
  compared_turnout <- left_join(turnout_simple, past_data_simple, by = c("state", "year"))
  
  ## pivot merged turnout data to longer format
  compared_turnout <- compared_turnout %>%
    rename(actual_turnout = Turnout,
           simulated_turnout = mean_turnout) %>%
    pivot_longer(cols = c(actual_turnout, simulated_turnout), 
                 names_to = "turnout_which",
                 values_to = "turnout")
  
  ## create plot comparing turnout between chosen states/years
  comparative_plot <- NULL
  
  if (!is.null(state1)) {
    comparative_plot <- ggplot(compared_turnout, aes(x = factor(year), y = turnout, fill = turnout_which)) +
      geom_col(position= "dodge") +
      facet_wrap(~state) +
      
      labs(title = "Actual v. simulated turnout", 
           x = "Election year", 
           y = "Turnout", 
           fill = "Turnout Type") +
      
      theme_minimal()
  }
  
  list(simulations = simulations, turnout_summary = turnout_summary, 
       comparative_plot = comparative_plot)
  
}

# multivariate version
simulate_scenario <- function(reg_model, past_data, n_sim = 1000, modify) {
  # extract dependent variable from model
  outcome <- all.vars(formula(reg_model))[1]
  outcome <- as.character(outcome)
  
  # extract regression coefficients and variance-covariance matrix
  coefs <- coef(reg_model)
  vcov_matrix <- vcov(reg_model)
  
  # modify the data
  new_data <- modify(past_data)
  
  # predicts impact on outcome variable
  prediction <- predict(reg_model, newdata = new_data)
  
  # simulate coefficient draws from a multivariate normal distribution
  simulations <- mvrnorm(n = n_sim, mu = coefs, Sigma = vcov_matrix)
  
  sim_outcomes <- sapply(1:n_sim, function(i){
    sim_prediction <- prediction + 
      (simulations[i, ]- coefs) %*% t(model.matrix(reg_model, new_data))
    # bound simulations between 0 and 100
    pmin(100, pmax(0, simulated_prediction))
  })
  
  # label results
  rownames(simulations) <- paste(past_data$State, past_data$Year, sep = "_")
  colnames(simulations) <- paste0("Simulation_", 1:n_sim)
  
  # summarize results using observed outcomes as the baseline
  outcome_summary <- data.frame(
    state = past_data$State,
    year = past_data$Year,
    baseline = past_data[[outcome]],
    mean_outcome = rowMeans(simulations),
    sd_outcome = apply(simulations, 1, sd),
    lower_CI = apply(simulations, 1, quantile, 0.025, na.rm = TRUE),
    upper_CI = apply(simulations, 1, quantile, 0.975, na.rm = TRUE))
  
  list(simulations = simulations, outcome_summary = outcome_summary)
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



