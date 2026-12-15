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
    dplyr::select(c(state, year, mean_turnout))
  
  past_data_simple <- past_data %>%
    dplyr::select(c(State, Year, Turnout)) %>%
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
simulate_scenario <- function(reg_model, past_data, n_sim = 1000, modify, bound = FALSE,
                              state1 = NULL, year1 = NULL) {
  if (length(n_sim) != 1 || is.na(n_sim) ||
      n_sim < 2 || n_sim != as.integer(n_sim)) {
    stop("n_sim must be an integer greater than or equal to 2.")
  }
  
  if (!is.function(modify)) {
    stop("modify must be a function.")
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
  
  outcome <- all.vars(formula(reg_model))[1]
  
  # extract dependent variable from model
  outcome <- as.character(outcome)
  if (!outcome %in% names(past_data)) {
    stop("The model outcome is not present in past_data.")
  }
  
  # extract regression coefficients and variance-covariance matrix
  coefs <- coef(reg_model)
  vcov_matrix <- vcov(reg_model)
  
  if (any(!is.finite(coefs)) || any(!is.finite(vcov_matrix))) {
    stop("coefficients or variance-covariance matrix contain non-finite values.")
  }
  
  if (!setequal(names(coefs), colnames(vcov_matrix)) ||
      !setequal(names(coefs), rownames(vcov_matrix))) {
    stop("Coefficient names do not match the covariance matrix.")
  }
  
  # Reorder covariance matrix to match coefficients
  vcov_matrix <- vcov_matrix[names(coefs), names(coefs), drop = FALSE]
  
  # modify the data
  new_data <- modify(past_data)
  
  if (nrow(new_data) != nrow(past_data)) {
    stop("modify must preserve the number of observations.")
  }
  
  # predicts impact on outcome variable
  prediction <- predict(reg_model, newdata = new_data)
  
  if (length(prediction) != nrow(new_data) ||
      any(!is.finite(prediction))) {
    stop("Predictions contain missing or non-finite values.")
  }
  
  X <- model.matrix(reg_model, data = new_data, type = "rhs")
  X <- X[, names(coefs), drop = FALSE]
  
  # simulate coefficient draws from a multivariate normal distribution
  coef_draws <- mvrnorm(n = n_sim, mu = coefs, Sigma = vcov_matrix)
  
  sim_outcomes <- sapply(1:n_sim, function(i){
    sim_prediction <- prediction + 
      (coef_draws[i, ]- coefs) %*% t(model.matrix(reg_model, new_data))
    # Optional bounds
    if (bound) {
      sim_prediction <- pmin(100, pmax(0, sim_prediction))}
    sim_prediction
  })
  
  # label results
  rownames(sim_outcomes) <- paste(past_data$State, past_data$Year, sep = "_")
  colnames(sim_outcomes) <- paste0("Simulation_", 1:n_sim)
  
  # summarize results using observed outcomes as the baseline
  outcome_summary <- data.frame(
    State = past_data$State,
    Year = past_data$Year,
    baseline = past_data[[outcome]],
    mean_outcome = rowMeans(sim_outcomes),
    sd_outcome = apply(sim_outcomes, 1, sd),
    lower_CI = apply(sim_outcomes, 1, quantile, 0.025, na.rm = TRUE),
    upper_CI = apply(sim_outcomes, 1, quantile, 0.975, na.rm = TRUE))
  
  outcome_summary$mean_change <-outcome_summary$mean_outcome - outcome_summary$baseline
  
  # merge simplified original and simulated outcome data
  
  outcome_simple <- outcome_summary %>%
    dplyr::select(State, Year, mean_outcome)
  
  past_data_simple <- past_data %>%
    dplyr::select(State, Year, all_of(outcome))
  
  compared_outcome <- left_join(outcome_simple, past_data_simple, by = c("State", "Year"))
  
  # join checks
  stopifnot(anyDuplicated(outcome_simple[c("State", "Year")]) == 0)
  stopifnot(anyDuplicated(past_data_simple[c("State", "Year")])==0)
  
  # pivot merged data to longer format
  compared_outcome <- compared_outcome %>%
    rename(actual_outcome = all_of(outcome),
           simulated_outcome = mean_outcome) %>%
    pivot_longer(
      cols = c(actual_outcome, simulated_outcome),
      names_to = "outcome_which",
      values_to = "outcome"
    )
  
  ## Create plot comparing actual and simulated outcomes
  
  comparative_plot <- NULL
  
  if (!is.null(state1)) {
    comparative_plot <- ggplot(compared_outcome,aes(x = factor(Year), y = outcome, fill = outcome_which)) +
      geom_col(position = "dodge") + facet_wrap(~State) +
      labs(title = "Actual vs. Simulated Outcome",
           x = "Election year",
           y = outcome,
           fill = "Outcome Type") + theme_minimal()
  }
  
  list(simulations = sim_outcomes, outcome_summary = outcome_summary, 
       comparative_plot = comparative_plot)
}

# model2 <- r2$models[[length(r2$models)]]
# sim <- simulate_scenario(model2, panel, modify = function(d) mutate(d, employed = employed + 3),
#                          state1 = "TX")
# mean(sim$simulations < 0 | sim$simulations > 100)
# range(sim$simulations)
# sum(sim$simulations == 100)
# 
# sim$comparative_plot
# 
# outcome_summary <- sim$outcome_summary
# mean(outcome_summary$mean_change)