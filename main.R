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

# MAKE THIS WORK :)
source("functions.R")

set.seed(123)
years_census <- c(2008, 2012, 2016, 2019, 2024)
years <- c(2008, 2012, 2016, 2020, 2024)

# PRIVATE CENSUS DATA LOADING - COMMENT THIS OUT IF YOU ARE NOT PARIS OR JULIA
# load census data - contains the following variables:
# STATEFIP, AGE, SEX, RACE, Educational Attainment (EDUC), Employment Status (EMPSTAT),
# and Income (INCWAGE)
if (!require("ipumsr")) stop("Reading IPUMS data into R requires the ipumsr package.
                             It can be installed using the following command: install.packages('ipumsr')")
ddi <- read_ipums_ddi("/Users/juliakostin/Desktop/Fall 2026/Stat 1560/usa_00003.xml")
data <- read_ipums_micro(ddi)
subset_df <- data[sample(nrow(data), size = 10000), ]

# PUBLIC CENSUS DATA LOADING: USE THIS IF YOU ARE NOT PARIS OR JULIA
# data <- read.csv('data/census.csv')


data_clean <- clean_census(subset_df) # clean census data - function in functions.R
demo_state <- estimate_sample(data_clean) # adjusts for survey design

votes <- read.csv('data/voter-turnout-count.csv') # voting data
voters <- read.csv('data/possible-voter-count.csv') # eligible voters
covi <- read_excel("data/COVI Values 1996-2024 website.xlsx") # cost of voting data

# combine the two voting data sets in a function in functions.R
turnout <- clean_df(voters, votes, covi) 

# heatmap of voter turnouts by state to examine for initial patterns
ggplot(turnout, aes(x = Year, y = State, fill = Turnout)) +
  geom_tile(color = "white") +
  scale_fill_gradient(low = "white", high = "steelblue") +
  labs(title = "Voter Turnout by State Across Presidential Elections",
    x = "Election Year",
    fill = "Turnout") + theme_minimal()


# REGRESSION ANALYSIS

# run a robustness check EXPLAIN WHY
result <- robustness_check(turnout)

# run the first panel regression on turnout data; outputs a table comparing models
r1 <- regression_one(turnout)
r1$table
r1$mde$mde_per_sd # minimum detectable effect

panel <- turnout %>%
  left_join(demo_state, by = c("State", "Year")) %>%
  left_join(med_income, by = c("State", "Year")) %>%
  # fixest::predict drops NA rows, which would misalign the simulation, so drop them up front
  filter(if_all(c(Turnout, COVI, med_income, employed, college), ~ !is.na(.x)))


# check merge worked properly --> TURN THIS INTO STOP IF NOT
colSums(is.na(turnout_full[, c("white", "black", "other_race", "female", "college", "employed")]))

# run the second panel regression on the turnout data with the census data
r2 <- regression_two(panel)
r2$table

# MAKE SURE ALL THIS WORKS AND ADD BASELINE AND CHANGE TO REGRESSION
# model2 <- feols(Turnout ~ COVI + MED_INCOME + UNEMPLOYED + HS_OR_LESS | State + Year, data = summary, vcov = ~State)
# ## predict function predicts turnout based on coefficients of above model
# summary$baseline_turnout <- predict(model2, newdata = summary) 
# summary$change <- summary$Turnout - summary$baseline_turnout  # NOTE: baseline not that similar to observed?


