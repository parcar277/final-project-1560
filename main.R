install.packages("ipumsr")
install.packages("readxl")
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

# PRIVATE CENSUS DATA LOADING - REMOVE THIS BEFORE FINAL SUBMISSION?
# load census data - contains the following variables:
# STATEFIP, AGE, SEX, RACE, Educational Attainment (EDUC), Employment Status (EMPSTAT),
# and Income (INCWAGE)
if (!require("ipumsr")) stop("Reading IPUMS data into R requires the ipumsr package.
                             It can be installed using the following command: install.packages('ipumsr')")
ddi <- read_ipums_ddi("/Users/juliakostin/Desktop/Fall 2026/Stat 1560/usa_00003.xml")
data <- read_ipums_micro(ddi)
subset_df <- data[sample(nrow(data), size = 10000), ]
write.csv(subset_df, file = "data/census.csv", row.names = FALSE)
# PUBLIC CENSUS DATA LOADING: USE THIS IF YOU ARE NOT PARIS OR JULIA
# data <- read.csv('data/census.csv')

# handle census data
data_clean <- clean_census(subset_df)
demo_state <- estimate_sample(data_clean) # adjusts for survey design

votes <- read.csv('data/voter-turnout-count.csv') # voting data
voters <- read.csv('data/possible-voter-count.csv') # eligible voters
covi <- read_excel("data/COVI Values 1996-2024 website.xlsx") # cost of voting data

# combine the two voting data sets in a function in functions.R
turnout <- clean_df(voters, votes, covi) 

# heatmap of voter turnouts by state to examine for initial patterns - KEEP OR REMOVE?
ggplot(turnout, aes(x = Year, y = State, fill = Turnout)) +
  geom_tile(color = "white") +
  scale_fill_gradient(low = "white", high = "steelblue") +
  labs(title = "Voter Turnout by State Across Presidential Elections",
    x = "Election Year",
    fill = "Turnout") + theme_minimal()

# can i make a heatmap look like the actual map? and maybe do that for change over time?

# REGRESSION ANALYSIS

# run a robustness check: whether the main estimate holds up when we change the sample/specification
rc <- robustness_check(turnout)
coefplot(rc$models, keep = "COVI") # what is this and shoul di use this for other functions?

# COVID event study - may remove
es <- covid_event_study(panel)
iplot(es$models)
iplot(es$models[[1]])
etable(es$models)

# run the first panel regression on turnout data; outputs a table comparing models
r1 <- regression_one(turnout)
r1$table
r1$mde$mde_per_sd # minimum detectable effect
saveRDS(r1, file = file.path("results", "regression_one.rds"))

# combine census and turnout data
panel <- turnout %>%
  left_join(demo_state, by = c("State", "Year")) %>%
  # drop NA values before predictions and simulations
  filter(if_all(c(Turnout, COVI, med_income, employed, college), ~ !is.na(.x)))


# check to ensure merge worked properly
stopifnot(all(colSums(is.na(panel[, c("white", "black", "female", "college", 
                                      "employed", "med_income")])) == 0))

# run the second panel regression on full data set
# UPDATE THESE TO LOOK AT REGISTRATION AND COND-REG TOO - SELECT FULL SET
# should probably add age too - figure out final combination
# can i incorporate the census data i just found?
r2 <- regression_two(panel, mid_vars = c("white", "female"), extra_vars = c("college", "employed"))
r2$table
regression_two(panel, mid_vars = "college", extra_vars = c("employed", "med_income"))
model2 <- regression_two(panel, extra_vars = c("med_income", "college", "employed"))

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


# SIMULATION CODE
results <- simulate_to(reg_model = m2, past_data = panel, n_sim  = 1000,
                       treatment_var = "employed", treatment = 3, 
                       state1 = c("Mississippi", "Connecticut")) # +3 percentage points employed

results$turnout_summary
results$comparative_plot
# not the best format for output; maybe do the iplot graph?


