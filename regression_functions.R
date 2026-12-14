#' @description Minimum detectable effect (80% power, 5% significance) for a
#' coefficient, expressed per one-standard-deviation change in the regressor.
#' @param model a single fixest model
#' @param data data frame the model was estimated on
#' @param mult power multiplier on the standard error (2.8 is 80% power at alpha = .05)
#' @return named list: mde_per_unit (in outcome units per 1 unit of var),
#'         mde_per_sd (in outcome units per 1 SD of var)
mde_for <- function(model, data, mult = 2.8) {
  # checks
  if (!inherits(model, "fixest")) {
    stop("model must be a fixest regression model.")
  }
  if (!"COVI" %in% names(data)) {
    stop("data must contain COVI.")
  }
  if (length(mult) != 1 || !is.finite(mult) || mult <= 0) {
    stop("mult must be a positive finite number.")
  }
  
  per_unit <- unname(mult * se(model)["COVI"]) # multiplies standard error by power
  list(mde_per_unit = per_unit,
       mde_per_se = per_unit * sd(data[["COVI"]], na.rm = TRUE))
}

#' @description Two-way (state + year) fixed effects with state-clustered SEs.
#' helper so all models share the same FE, clustering, and weighting conventions.
#' @param outcomes character vector of dependent variables
#' @param rhs right-hand side as a string
#' @param data data frame
#' @param weights NULL for unweighted, or a one-sided formula such as ~VEP
#' @return model as a fixest object
fit_twfe <- function(outcomes, rhs, data, weights = NULL) {
  # checks
  if (missing(outcomes) || length(outcomes) == 0 || anyNA(outcomes) || any(outcomes == "")) {
    stop("Provide at least one valid outcome variable.")
  }
  if (missing(rhs) || length(rhs) != 1 || is.na(rhs) || rhs == "") {
    stop("rhs must be a nonempty formula expression.")
  }
  if (!all(c("State", "Year") %in% names(data))) {
    stop("data must contain State and Year.")
  }
  
  # creates the left hand side of the formula
  lhs <- if(length(outcomes) > 1) {
    paste0("c(", paste(outcomes, collapse = ", "), ")")
  } else {
      outcomes
  }
  # converts given independent variables into formula
  fml <- as.formula(paste(lhs, "~", rhs, "| State + Year"))
  
  required_vars <- all.vars(fml)
  missing_vars <- setdiff(required_vars, names(data))
  if (length(missing_vars) > 0) {
    stop(
      "Missing variables: ",
      paste(missing_vars, collapse = ", ")
    )
  }
  
  feols(fml, data = data, weights = weights, vcov = ~State)
}

#' @description How is COVI related to turnout?
#' Compares (1) an unweighted baseline, where every state-year counts equally,
#' with (2) VEP-weighted models, where larger eligible populations count more,
#' for three outcomes: overall turnout (votes / VEP), registration rate
#' (registered / VEP), and conditional turnout (votes / registered).
#' All models use state and year fixed effects and state-clustered errors.
#' @param turnout data frame produced by clean_df()
#' @return list with models (named list of fixest models), table (etable
#'         output), and mde (minimum detectable effect of the baseline model)
simple_regression <- function(turnout) {
  # checks
  required_vars <- c("State", "Year", "Turnout", "COVI", "Registration", "cond_turnout", "VEP")
  missing_vars <- setdiff(required_vars, names(turnout))
  if (length(missing_vars) > 0) {
    stop("Missing required variables: ", paste(missing_vars))
  }
  if (nrow(turnout) == 0) {
    stop("turnout contains no observations.")
  }
  # check missing values
  na_counts <- colSums(is.na(turnout[required_vars]))
  if (any(na_counts > 0)) {
    warning("Missing values detected")
  }
  
  unweighted <- fit_twfe("Turnout", "COVI", turnout)
  weighted <- fit_twfe(c("Turnout", "Registration", "cond_turnout"), "COVI",
                       turnout, weights = ~VEP)
  
  models <- c(list(Unweighted = unweighted), setNames(as.list(weighted),
                                                      c("Weighted", "Registration", "Conditional Turnout")))
  
  tab <- etable(models, headers = names(models), fitstat = ~ n + r2 + wr2)
  mde <- mde_for(unweighted, turnout)
  
  return(list(models = models, table = tab, mde = mde))
}

#' @description Does the COVI-turnout relationship survive demographic controls?
#' Estimates VEP-weighted turnout models with controls added in stages:
#' baseline (COVI only), then adds mid_vars, then with extra_vars too.
#' @param turnout_full data frame with voting and census data 
#' @param mid_vars character vector of controls for the middle model
#' @param extra_vars character vector of controls added on top of mid_vars in
#'        the final model 
#' @return list with models and table
full_regression <- function(turnout_full, dep_var = "Turnout", mid_vars = NULL, extra_vars) {
  # checks for valid variable inputs
  missing_vars <- setdiff(c(mid_vars, extra_vars), names(turnout_full))
  if (length(missing_vars) > 0){
    stop("Not in data: ", paste(missing_vars))
  }
  if (length(dep_var) != 1 || is.na(dep_var) || dep_var == "") {
    stop("Provide exactly one valid dependent variable.")
  }
  if (length(mid_vars) == 0 && length(extra_vars) == 0) {
    stop("Provide at least one of mid_vars or extra_vars.")
  }
  if (anyNA(c(mid_vars, extra_vars)) || any(c(mid_vars, extra_vars) == "")) {
    stop("Control variable names cannot be missing or empty.")
  }
  if (anyDuplicated(c(mid_vars, extra_vars))) {
    stop("Duplicate control variables detected.")
  }
  if ("COVI" %in% c(mid_vars, extra_vars)) {
    stop("COVI should not be included in mid_vars or extra_vars.")
  }
  
  # csw0() = cumulative stepwise, including the no-controls baseline
  stages <- Filter(length, list(mid_vars, extra_vars)) # removes elements of length 0
  stages <- vapply(stages, paste, character(1), collapse = " + ") # convert to formula string
  rhs <- paste0("COVI + csw0(", paste(stages, collapse = ", "), ")") # construct rhs
  
  # run the regressions with helper function
  multi <- fit_twfe(dep_var, rhs, turnout_full, weights = ~VEP)
  
  labels <- c("Baseline",
              if (length(stages) == 1) "Controls" else c("Middle", "All Controls"))
  models <- setNames(as.list(multi), labels)
  
  return(list(models = models,
       table = etable(models, headers = names(models))))
}

#' @description runs scenarios of adjusted datasets
#' @param model model used for prediction
#' @param data dataset used
#' @param modify modification made for counterfactual scenario
#' @return dataframe with simulated turnout and turnout_difference
run_scenario <- function(model, data, modify) {
  out <- modify(data)
  out$simulated_turnout <- predict(model, newdata = out)
  out$turnout_diff <- out$simulated_turnout - out$baseline_turnout
  out
}

# KEEPING OR NO? IS THIS EVEN WHAT I WANTED ORIGINALLY? add documentation
summarise_gaps <- function(data, gap, by = "Year", weight = "VEP") {
  data %>%
    group_by(across(all_of(by))) %>%
    summarise(mean_gap = weighted.mean(.data[[gap]], .data[[weight]], na.rm = TRUE),
              share_positive = mean(.data[[gap]] > 0, na.rm = TRUE),
              .groups = "drop")
}

#' @description Robustness checks for the COVI-turnout relationship (all models
#' VEP-weighted, with state and year fixed effects and state-clustered errors):
#'  1. baseline
#'  2. No COVID election year
#'  3. baseline on the lead-COVI sample 
#'  4. placebo: adds next election's COVI. Future rules shouldn't change current
#'     turnout, so its coefficient should be near zero
#' @param turnout data frame with State, Year, Turnout, COVI, VEP
#' @return list with models and table
robustness_check <- function(turnout) {
  turnout <- turnout %>%
    arrange(State, Year) %>%
    group_by(State) %>%
    mutate(covi_lead = if_else(lead(Year) == Year + 4, lead(COVI), NA_real_)) %>%
    ungroup()
  lead_sample <- filter(turnout, !is.na(covi_lead))
  
  models <- list(
    "Base" = fit_twfe("Turnout", "COVI", turnout, weights = ~VEP),
    "No 2020" = fit_twfe("Turnout", "COVI", filter(turnout, Year != 2020), weights = ~VEP),
    "Base (lead sample)" = fit_twfe("Turnout", "COVI", lead_sample, weights = ~VEP),
    "Leading COVI" = fit_twfe("Turnout", "COVI + covi_lead", lead_sample, weights = ~VEP))
  
  list(models = models,
       table  = etable(models, headers = names(models), fitstat = ~ n + r2 + wr2))
}

#' @description 2020 event study. Each state's change in COVI
#' between a base year and the COVID shock year is interacted with year dummies. 
#' Pre-period coefficients are a pre-trend check; shock-year
#' and later coefficients show whether larger COVI changes were followed by
#' larger or smaller changes in the outcome.
#' @param panel data frame with State, Year, COVI, VEP and the outcomes
#' @param outcomes dependent variables; several are estimated in one call
#' @return list with `models` (fixest_multi; plot with iplot()) and `data`
covid_event_study <- function(panel, outcomes = c("Turnout", "Registration", "cond_turnout")) {
  # state-level change in COVI between the two years
  chg <- panel %>%
    filter(Year %in% c(2016, 2020)) %>%
    select(State, Year, COVI) %>%
    pivot_wider(names_from = Year, values_from = COVI, names_prefix = "y") %>%
    transmute(State, dCOVI = y2020 - y2016)
  
  panel2 <- left_join(panel, chg, by = "State")
  
  rhs <- sprintf("i(Year, dCOVI, ref = %d)", 2016)
  models <- fit_twfe(outcomes, rhs, panel2, weights = ~VEP)
  
  list(models = models, data = panel2) # i don't think i need to return the data
}


