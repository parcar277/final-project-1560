## this file will contain all tests for functions and intermediate/final outputs ##
library(testthat)
library(fixest)

source("main.R")

set.seed(123)
d <- expand.grid(State = paste0("S", seq_len(10)),
                 Year = 2000 + seq_len(8),
                 stringsAsFactors = FALSE)
n <- nrow(d)
d$COVI <- rnorm(n)
d$VEP <- runif(n, 1e5, 1e6)
d$Turnout <- 0.5 + 0.1 *d$COVI + rnorm(n, sd = 0.02)
d$Registration <- 0.70 + 0.05 * d$COVI + rnorm(n, sd = 0.02)
d$cond_turnout <- 0.75 + 0.03 * d$COVI + rnorm(n, sd = 0.02)

m <- fit_twfe("Turnout", "COVI", d)

# 1. MDE tests

test_that("mde_for validates its inputs", {
  expect_error(mde_for(m, d, mult = 0), "positive finite")
  expect_error(mde_for(m, d, mult = -1), "positive finite")
  expect_error(mde_for(m, d, mult = c(2, 3)), "positive finite")
})

test_that("mde_for ignores NAs in COVI when computing the SD", {
  d$COVI[1:3] <- NA
  res <- mde_for(m, d)
  expect_true(is.finite(res$mde_per_sd))
  expect_equal(res$mde_per_sd, res$mde_per_unit * sd(d$COVI, na.rm = TRUE))
})

# 2. fit_TWFE
test_that("fit_twfe validates its inputs", {
  expect_error(fit_twfe("", "COVI", d), "valid outcome")
  expect_error(fit_twfe("Turnout", "", d), "rhs")
  expect_error(fit_twfe("Turnout", c("COVI", "VEP"), d), "rhs")
  expect_error(fit_twfe("Turnout", "not_a_column", d), "Missing variables")
  expect_error(fit_twfe("Turnout", "COVI", d[, c("Year", "COVI", "Turnout")]),
               "State and Year")
})

test_that("fit_twfe returns a single model for one outcome", {
  expect_named(coef(m), "COVI")
  expect_setequal(m$fixef_vars, c("State", "Year"))
})

test_that("fit_twfe returns a multi-model object for several outcomes", {
  m <- fit_twfe(c("Turnout", "Registration"), "COVI", d)
  expect_s3_class(m, "fixest_multi")
  expect_length(as.list(m), 2)
})

test_that("fit_twfe matches a direct feols call", {
  ref <- feols(Turnout ~ COVI | State + Year, data = d, cluster = ~State)
  expect_equal(coef(m), coef(ref))
  expect_equal(se(m), se(ref))
})


# 3. Simple Regression

test_that("simple_regression validates its input", {
  expect_error(simple_regression(d[, setdiff(names(d), "VEP")]), 
               "Missing required variables: VEP")
  expect_error(simple_regression(d[0, ]), "no observations")
})

test_that("simple_regression models use the right outcomes and weights", {
  res <- simple_regression(d)
  ref_w <- feols(Turnout ~ COVI | State + Year, data = d, weights = ~VEP, vcov = ~State)
  expect_equal(coef(res$models$Weighted), coef(ref_w))
  expect_null(res$models$Unweighted$weights)
})

test_that("simple_regression produces an etable", {
  res <- simple_regression(d)
  expect_true(is.data.frame(res$table) || inherits(res$table, "etable_df") ||
                inherits(res$table, "tbl"))
  expect_gt(nrow(res$table), 0)
})

# 4. Full Regression

d$Income <- rnorm(n)
d$Pct_College <- rnorm(n)
d$Pct_Urban <- rnorm(n)

test_that("full_regression rejects controls that are not in the data", {
  expect_error(full_regression(d, mid_vars = "nope", extra_vars = "Income"),
               "Not in data")
  expect_error(full_regression(d, mid_vars = "Income", extra_vars = "nope"),
               "Not in data")
})

test_that("full_regression rejects an invalid dep_var", {
  expect_error(full_regression(d, dep_var = c("Turnout", "Registration"),
                               mid_vars = "Income", extra_vars = "Pct_Urban"),
               "exactly one")
  expect_error(full_regression(d, dep_var = "",
                               mid_vars = "Income", extra_vars = "Pct_Urban"),
               "exactly one")
  expect_error(full_regression(d, dep_var = "not_a_column",
                               mid_vars = "Income", extra_vars = "Pct_Urban"),
               "Missing variables")
})

test_that("full_regression requires at least one control", {
  expect_error(full_regression(d, mid_vars = NULL, extra_vars = NULL),
               "at least one")
})

test_that("full_regression rejects duplicate controls", {
  expect_error(full_regression(d, mid_vars = c("Income", "Income"),
                               extra_vars = "Pct_Urban"), "Duplicate")
  expect_error(full_regression(d, mid_vars = "Income", extra_vars = "Income"), "Duplicate")
})

test_that("full_regression rejects COVI as a control", {
  expect_error(full_regression(d, mid_vars = "COVI", extra_vars = "Income"),
               "COVI should not")
  expect_error(full_regression(d, mid_vars = "Income", extra_vars = "COVI"),
               "COVI should not")
})

test_that("full_regression fails clearly when required columns are absent", {
  expect_error(full_regression(d[, setdiff(names(d), "State")],
                               mid_vars = "Income", extra_vars = "Pct_Urban"),
               "State and Year")
})

test_that("full_regression with both stages returns three nested models", {
  res <- full_regression(d, mid_vars = c("Income", "Pct_College"),
                         extra_vars = "Pct_Urban")
  expect_named(res$models, c("Baseline", "Middle", "All Controls"))
  expect_setequal(names(coef(res$models$Baseline)), "COVI")
  expect_setequal(names(coef(res$models$Middle)),
                  c("COVI", "Income", "Pct_College"))
  expect_setequal(names(coef(res$models[["All Controls"]])),
                  c("COVI", "Income", "Pct_College", "Pct_Urban"))
})

test_that("full_regression with a single stage returns proper output", {
  only_mid <- full_regression(d, mid_vars = c("Income", "Pct_College"), extra_vars = NULL)
  expect_setequal(names(coef(only_mid$models$Controls)),
                  c("COVI", "Income", "Pct_College"))
  only_extra <- full_regression(d, mid_vars = NULL, extra_vars = "Pct_Urban")
  expect_setequal(names(coef(only_extra$models$Controls)),
                  c("COVI", "Pct_Urban"))
})

test_that("full_regression models match direct feols calls", {
  res <- full_regression(d, mid_vars = c("Income", "Pct_College"), extra_vars = "Pct_Urban")
  ref_base <- feols(Turnout ~ COVI | State + Year, data = d,
                    weights = ~VEP, vcov = ~State)
  ref_all <- feols(Turnout ~ COVI + Income + Pct_College + Pct_Urban |
                     State + Year, data = d, weights = ~VEP, vcov = ~State)
  
  expect_equal(coef(res$models$Baseline), coef(ref_base))
  expect_equal(coef(res$models[["All Controls"]]), coef(ref_all))
})

test_that("full_regression respects dep_var", {
  res <- full_regression(d, dep_var = "Registration",
                         mid_vars = "Income", extra_vars = "Pct_Urban")
  deps <- vapply(res$models, function(m) all.vars(m$fml)[1], character(1))
  expect_true(all(deps == "Registration"))
})

# 5. Run Scenario
# model is a simple TWFE model; baseline_turnout = its own fitted prediction
d$baseline_turnout <- predict(m, newdata = d)

test_that("run_scenario with an identity modify gives zero differences", {
  out <- run_scenario(m, d, identity)
  expect_equal(out$turnout_diff, rep(0, nrow(d)), tolerance = 1e-8)
  expect_equal(out$simulated_turnout, out$baseline_turnout, tolerance = 1e-8)
})

test_that("run_scenario difference equals coef * change in COVI", {
  b <- unname(coef(m)["COVI"])
  out <- run_scenario(m, d, function(df) { df$COVI <- df$COVI - 0.5; df })
  expect_equal(out$turnout_diff, rep(-0.5 * b, nrow(d)))
})

test_that("run_scenario keeps rows and columns and adds the two new ones", {
  out <- run_scenario(m, d, function(df) { df$COVI <- df$COVI + 1; df })
  
  expect_equal(nrow(out), nrow(d))
  expect_true(all(names(d) %in% names(out)))
  expect_true(all(c("simulated_turnout", "turnout_diff") %in% names(out)))
  expect_equal(out$turnout_diff, out$simulated_turnout - out$baseline_turnout)
})

test_that("run_scenario does not mutate the input data", {
  before <- d
  run_scenario(m, d, function(df) { df$COVI <- df$COVI + 1; df })
  
  expect_identical(d, before)
  expect_false("simulated_turnout" %in% names(d))
})

test_that("run_scenario errors if modify is not a function", {
  expect_error(run_scenario(m, d, "not a function"))
})

# 6. simulation_to

test_that("simulation runs n_sim times", {
  expect_equal(ncol(results_two_states$simulations), 1000)
})

test_that("number of observations match for chosen states", {
  expect_equal(nrow(results_two_states$turnout_summary), 6)
})

test_that("each state has observations for all five election years", {
  each_state_years <- results_all_states$turnout_summary %>%
    group_by(state) %>%
    summarize(n_years = length(unique(year)))
  
  expect_true(all(each_state_years$n_years == 5))
})

test_that("invalid arguments will stop function from running", {
  expect_error(simulate_to(m2, panel, 10, "invalid_var", 3), "variable not in dataset")
  expect_error(simulate_to(m2, panel, 10, "employed", 3, state1 = "67"), "state not in dataset")
  expect_error(simulate_to(m2, panel, 10, "employed", 3, year1 = "67"), "year not in dataset")
})
