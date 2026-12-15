install.packages("ipumsr")
install.packages("readxl")
library(ggfixest)
library(dplyr)
library(tidyverse)
library(ipumsr)
library(readxl)
library(ggplot2)
library(fixest)
library(ipumsr)
library(survey)
library(MASS)

source("clean_functions.R")
source("regression_functions.R")
source("simulation.R")

set.seed(123)
years_census <- c(2008, 2012, 2016, 2019, 2024)
years <- c(2008, 2012, 2016, 2020, 2024)

# ------------------------------------------------------------------------------
# 1. DATA IMPORTATION AND CLEANING
# ------------------------------------------------------------------------------

# We uploaded cleaned census data because the file was too big to publish. 
# the below code is demonstrative; do not run.

# if (!require("ipumsr")) stop("Reading IPUMS data into R requires the ipumsr package.
#                              It can be installed using the following command: install.packages('ipumsr')")
# ddi <- read_ipums_ddi("/Users/juliakostin/Desktop/Fall 2026/Stat 1560/usa_00003.xml")
# data <- read_ipums_micro(ddi)
# 
# # handle census data
# data_clean <- clean_census(data)
# demo_state <- estimate_sample(data_clean) # adjusts for survey design

# PUBLIC CENSUS DATA LOADING: USE THIS IF YOU ARE NOT PARIS OR JULIA
demo_state <- read.csv('data/demo_state')

votes <- read.csv('data/voter-turnout-count.csv') # voting data
voters <- read.csv('data/possible-voter-count.csv') # eligible voters
covi <- read_excel("data/COVI Values 1996-2024 website.xlsx") # cost of voting data

# combine the two voting data sets in a function in functions.R
turnout <- clean_df(voters, votes, covi) 

# ------------------------------------------------------------------------------
# 2. EXPLORATORY DATA ANALYSIS - should i save these outputs??
# ------------------------------------------------------------------------------
# plot turnout relative to national average per state-year
turnout %>%
  group_by(Year) %>%
  mutate(gap = Turnout - weighted.mean(Turnout, VEP)) %>%
  ungroup() %>%
  mutate(State = reorder(State, gap, FUN = mean)) %>%
  ggplot(aes(factor(Year), State, fill = gap)) + geom_tile(color = "white") +
  scale_fill_gradient2(low = "firebrick", mid = "white", high = "steelblue",
                       midpoint = 0, name = "Gap (%)") +
  labs(title = "Turnout Relative to the National Average",
       x = "Election Year") +
  theme_minimal()
# ggsave("result/my_plot.png", plot = p, width = 6, height = 4) if yes

# plot turnout vs COVI
turnout %>%
  arrange(State, Year) %>%
  group_by(State) %>%
  mutate(dTurnout = Turnout - lag(Turnout),
         dCOVI = COVI - lag(COVI)) %>%
  ungroup() %>%
  filter(!is.na(dTurnout), !is.na(dCOVI)) %>%
  ggplot(aes(x = dCOVI, y = dTurnout)) +
  geom_hline(yintercept = 0, color = "gray") +
  geom_vline(xintercept = 0, color = "gray") +
  geom_point(alpha = 0.6, color = "steelblue") +
  geom_smooth(method = "lm", se = TRUE, color = "firebrick", linewidth = 0.7) +
  facet_wrap(~ Year) +
  labs(title = "Change in Turnout vs. Change in Cost of Voting",
       x = "Change in COVI", y = "% Change in Turnout") +
  theme_minimal()

# run a robustness check: whether the main estimate holds up when we change the specification
rc <- robustness_check(turnout)
ggcoefplot(rc$models, keep = "COVI") + theme(legend.position = "bottom")
rc$table
saveRDS(rc, file = file.path("results", "robustness_check"))

# COVID event study
es <- covid_event_study(panel)
ggiplot(es$models) + theme(legend.position = "bottom")
etable(es$models)
saveRDS(es, file = file.path("results", "COVID_event_study"))

# ------------------------------------------------------------------------------
# 3. SIMPLE REGRESSION
# ------------------------------------------------------------------------------

# run the first panel regression on turnout data; outputs a table comparing models
r1 <- simple_regression(turnout)
r1$table
r1$mde$mde_per_sd # minimum detectable effect
saveRDS(r1, file = file.path("results", "simple_regression"))

# ------------------------------------------------------------------------------
# 3. FULL REGRESSION
# ------------------------------------------------------------------------------

# combine census and turnout data
panel <- turnout %>%
  left_join(demo_state, by = c("State", "Year")) %>%
  # drop NA values before predictions and simulations
  filter(if_all(c(Turnout, COVI, med_income, employed, college), ~ !is.na(.x)))

# check to ensure merge worked properly
stopifnot(all(colSums(is.na(panel[, c("white", "black", "female", "college", 
                                      "employed", "med_income")])) == 0))

# run the second panel regression on full data set
r2 <- full_regression(panel, dep_var = "Turnout", mid_vars = c("employed", "college"), 
                      extra_vars = c("white", "female", "med_income"))
r2$table
r3 <- full_regression(panel, dep_var = "Registration", mid_vars = c("employed", "college"), 
                      extra_vars = c("white", "female", "med_income"))
r3$table
r4 <- full_regression(panel, dep_var = "cond_turnout", mid_vars = c("employed", "college"), 
                      extra_vars = c("white", "female", "age"))
r4$table
saveRDS(r2, "results/turnout_results.rds")
saveRDS(r3, "results/registration_results.rds")
saveRDS(r4, "results/conditional_turnout_results.rds")


# ------------------------------------------------------------------------------
# 3. WHAT DO I CALL THIS SECTION
# ------------------------------------------------------------------------------

model2 <- full_regression(panel, extra_vars = c("med_income", "college", "employed"))

# COUNTERFACTUAL SCENARIOS - are these for testing the simulation?
m2 <- model2$models[["Controls"]] 
panel$baseline_turnout <- predict(m2, newdata = panel)
panel$change <- panel$Turnout - panel$baseline_turnout   # observed vs. fitted
plot(panel$change)

# what are we actually doing with these?
covi_plus_one <- run_scenario(m2, panel, function(d) mutate(d, COVI = COVI + 1))
covi_all_equal <- run_scenario(m2, panel, function(d) mutate(d, COVI = 2.2))
income_level_rises <- run_scenario(m2, panel, function(d) mutate(d, med_income = med_income * 1.6))
employment_up_3pts <- run_scenario(m2, panel, function(d) mutate(d, employed = employed + 3))

# determine what to do with this
summarise_gaps(income_level_rises, "turnout_diff", by = "Year")


# ------------------------------------------------------------------------------
# 4. WRITE THE CODE TO RUN THE SIMULATION
# ------------------------------------------------------------------------------

results <- simulate_to(reg_model = m2, past_data = panel, n_sim  = 1000,
                       treatment_var = "employed", treatment = 3, 
                       state1 = c("Mississippi", "Connecticut")) # +3 percentage points employed

results$turnout_summary
results$comparative_plot
# not the best format for output; maybe do the iplot graph?


