
library(tidyverse)
library(dplyr)
library(readr)

set.seed(123)

## Import past election data from MIT Data-verse, import demographic data from IPUMS, import COVI data
knitr::opts_chunk$set(echo = TRUE)
library(dplyr)
library(tidyverse)
install.packages("ipumsr")
library(ipumsr)
install.packages("readxl")
library(readxl)
library(ggplot2)
library(fixest)

years_census <- c(2008, 2012, 2016, 2019, 2024)
years <- c(2008, 2012, 2016, 2020, 2024)
if (!require("ipumsr")) stop("Reading IPUMS data into R requires the ipumsr package. It can be installed using the following command: install.packages('ipumsr')")

# import the census dataset
ddi <- read_ipums_ddi("~/STAT1560/final project/usa_00008.xml")
data <- read_ipums_micro(ddi)

# clean the census data set
data_clean <- data %>%
  select(-c(SERIAL, CBSERIAL, HHWT, GQ, PERNUM, PERWT, RACED, EMPSTATD, EDUC)) %>%
  filter(!CITIZEN %in% c(0, 9)) %>% # remove invalid inputs
  filter(!EMPSTAT %in% c(0,9)) %>% # remove invalid inputs
  filter(!EDUCD %in% c(000, 001, 999)) %>% # remove invalid inputs
  filter(SEX != 9) %>% # remove invalid inputs
  filter(STATEFIP < 57) %>% # remove non-US states
  filter(YEAR %in% years_census) # select relevant years

data_clean <- data_clean %>% 
  filter(CITIZEN %in% c(1,2)) %>% # select only US-citizens
  filter(between(AGE, 18, 90)) # keep only voting aged citizens

data_clean <- data_clean %>%
  mutate(
    SEX = factor(SEX, # factor sex
                 levels = c(1, 2),
                 labels = c("Male", "Female")),
    RACE = factor(case_when( # factor race
      RACE == 1 ~ "White",
      RACE == 2 ~ "Black",
      RACE == 3 ~ "AI/AN",
      RACE <= 6 ~ "AAPI",
      RACE == 7 ~ "Other",
      TRUE ~ "Multi")),
    EDUCD = factor(case_when( # review these groupings 
      EDUCD <=061 ~ "Less than HS",
      EDUCD <=100 ~ "HS",
      EDUCD <=113 ~ "Bachelors",
      EDUCD == 114 ~ "Masters",
      TRUE ~ "Doctorate"), 
      ordered = TRUE),
    EMPSTAT = factor(EMPSTAT, levels = c(1,2,3), # factor employment
                     labels = c("Employed", "Unemployed", "Out of Labor Force")))


sampled_df <- data_clean[sample(nrow(data_clean), size = 10), ]

counts <- data_clean %>% 
  group_by(COUNTYFIP, YEAR) %>%
  summarise(eligible = n())

# inspect variables
hist(data_clean$AGE)
hist(log(data_clean$INCWAGE))

# import voting and voter eligibility data
# votes <- read.csv('/Users/juliakostin/Downloads/turnout/voter-turnout-count.csv')
# voters <- read.csv('/Users/juliakostin/Downloads/turnout/possible-voter-count.csv')
votes <- read.csv("~/STAT1560/final project/turnout/voter-turnout-count.csv")
voters <- read.csv("~/STAT1560/final project/turnout/possible-voter-count.csv")

# clean eligible voters
voters <- voters %>%
  filter(Year %in% years) %>% # select only relevant years
  select(-c(VAP, CVAP))

votes <- votes %>%
  filter(Year %in% years) %>% # select only relevant years
  filter(Phase == "General") %>% # only general elections
  filter(Position == "President") %>% # only presidential elections
  select(-c(Flag, Phase, Position))


# import and clean cost of voting data
# covi <- read_excel("/Users/juliakostin/Desktop/Fall 2026/COVI Values 1996-2024 website.xlsx")
covi <- read_excel("~/STAT1560/final project/COVI Values 1996-2024 website.xlsx")

covi <- covi %>% 
  filter(year %in% years) %>% 
  select(-c(statenu, InitialCOVI, InitialRank)) %>%
  # keep the covid values only for 2020
  mutate(
    FinalCOVI = coalesce(COVIDCOVI, FinalCOVI), 
    FinalRank = coalesce(COVIDRank, FinalRank)
  ) %>%
  select(-c(COVIDCOVI, COVIDRank, COVI2022_IRT, COVI2022_IRTrank))

colnames(covi) <- c("State", "Year", "COVI", "Rank")

# recode state abbreviations for joining data sets
covi <- covi %>%
  mutate(State = recode(State,
                        "AL" = "Alabama",
                        "AK" = "Alaska",
                        "AZ" = "Arizona",
                        "AR" = "Arkansas",
                        "CA" = "California",
                        "CO" = "Colorado",
                        "CT" = "Connecticut",
                        "DE" = "Delaware",
                        "FL" = "Florida",
                        "GA" = "Georgia",
                        "HI" = "Hawaii",
                        "ID" = "Idaho",
                        "IL" = "Illinois",
                        "IN" = "Indiana",
                        "IA" = "Iowa",
                        "KS" = "Kansas",
                        "KY" = "Kentucky",
                        "LA" = "Louisiana",
                        "ME" = "Maine",
                        "MD" = "Maryland",
                        "MA" = "Massachusetts",
                        "MI" = "Michigan",
                        "MN" = "Minnesota",
                        "MS" = "Mississippi",
                        "MO" = "Missouri",
                        "MT" = "Montana",
                        "NE" = "Nebraska",
                        "NV" = "Nevada",
                        "NH" = "New Hampshire",
                        "NJ" = "New Jersey",
                        "NM" = "New Mexico",
                        "NY" = "New York",
                        "NC" = "North Carolina",
                        "ND" = "North Dakota",
                        "OH" = "Ohio",
                        "OK" = "Oklahoma",
                        "OR" = "Oregon",
                        "PA" = "Pennsylvania",
                        "RI" = "Rhode Island",
                        "SC" = "South Carolina",
                        "SD" = "South Dakota",
                        "TN" = "Tennessee",
                        "TX" = "Texas",
                        "UT" = "Utah",
                        "VT" = "Vermont",
                        "VA" = "Virginia",
                        "WA" = "Washington",
                        "WV" = "West Virginia",
                        "WI" = "Wisconsin",
                        "WY" = "Wyoming"
  ))


## Data cleaning + merging
## 
##
# merge voters and votes for turnout percentage calculations
# REVIEW THIS!!!
turnout <- inner_join(voters, votes, by = c("State", "Year"))
turnout <- turnout %>%
  mutate(Turnout = Count / Registered * 100) %>% # percentage of registered voters who voted
  mutate(Registration = Registered/VEP * 100) # percentage of eligible voters who voted


# visualize
turnout_graphic <-
  ggplot(turnout, aes(x = Year, y = State, fill = Turnout)) +
    geom_tile(color = "white") +
    scale_fill_gradient(low = "white", high = "steelblue") +
    labs(title = "Voter Turnout by State Across Presidential Elections",
      x = "Election Year", fill = "Turnout (%)") +
    theme_minimal()

turnout <- left_join(turnout, covi, by = c("State", "Year"))


## regress COVI score on voter turnout per state per year
model <- feols(Turnout ~ COVI | State + Year, data = turnout, vcov = ~State)
summary(model)

# model_pooled <- feols(Turnout ~ COVI, data = turnout, vcov = ~State)
# model_state <- feols(Turnout ~ COVI | State, data = turnout, vcov = ~State)
# model_twfe <- feols(Turnout ~ COVI | State + Year, data = turnout, vcov = ~State)
# etable(model_pooled, model_state, model_twfe)


## Simulate election.

## STEPS:
## run regression to see what factors are most correlated with higher/lower COVI scores?
## match states to fip codes in data_clean, calculate/summarize unemployment rate, 
##   median income level, percent with college degree per state per year (250 obs of 4 vars)
## find some way to switch the statistics by state*year
## output: new turnout percentages, ideally higher/lower by a significant amount


############################################################################
############################################################################

## create DF of educational attainment, employment, income level 
economic_ind <- data_clean %>%
  group_by(STATEFIP, YEAR) %>%
  select(STATEFIP, YEAR, EDUCD, EMPSTAT, INCWAGE)

## replaces state fip codes with state name in a new column
state_lookup <- data.frame(
  statefip = c(1, 2, 4, 5, 6, 8, 9, 10, 11, 12,
               13, 15, 16, 17, 18, 19, 20, 21, 22, 23,
               24, 25, 26, 27, 28, 29, 30, 31, 32, 33,
               34, 35, 36, 37, 38, 39, 40, 41, 42, 44,
               45, 46, 47, 48, 49, 50, 51, 53, 54, 55, 56),
  state = c(state.name[1:8], "District of Columbia", state.name[9:50])
)

economic_ind$STATE <- state_lookup$state[
  match(as.numeric(economic_ind$STATEFIP), state_lookup$statefip)
]

## additional cleaning / reordering
economic_ind <- economic_ind[, c(1, which(names(economic_ind) == "STATE"), 
                 which(names(economic_ind) != "STATE" & seq_along(economic_ind) != 1))]

economic_ind$YEAR[economic_ind$YEAR == 2019] <- 2020

summary <- economic_ind %>%
  rename(State = STATE, Year = YEAR) %>%
  group_by(STATEFIP, State, Year) %>%
  summarize(N = n(), 
            COLLEGE = ( sum(EDUCD == "Bachelors" | EDUCD == "Masters" | EDUCD == "Doctorate") ) / (sum(!is.na(EDUCD))),  ## CHANGE TO COLLEGE
            UNEMPLOYED = ( sum(EMPSTAT == "Unemployed") ) / (sum(!is.na(EMPSTAT))),
            MED_INCOME = median(INCWAGE[!is.na(INCWAGE) & INCWAGE > 0]))  ## mean seems really low

summary <- left_join(summary, turnout, by = c("State", "Year"))

summary <- summary %>% 
  filter(State != "District of Columbia")

## FE-OLS model regressing turnout on COVI score + economic indicator variables
model2 <- feols(Turnout ~ COVI + MED_INCOME + UNEMPLOYED + COLLEGE | State + Year, data = summary, vcov = ~State)


## predict function predicts turnout based on coefficients of above model
summary$baseline_turnout <- predict(model2, newdata = summary) 

summary$change <- summary$Turnout - summary$baseline_turnout  # NOTE: baseline not that similar to observed?


### ADD 1 TO COVI SCORE
covi_plus_one <- summary %>%
  mutate(COVI = COVI + 1)

covi_plus_one$simulated_turnout <- predict(model2, newdata = covi_plus_one) # predicts and creates column of new turnout based on treatment

covi_plus_one <- covi_plus_one %>%
  mutate(turnout_diff = simulated_turnout-baseline_turnout)

### ALL COVI SCORES EQUAL
covi_all_equal <- summary %>%
  mutate(COVI = 2.2)

covi_all_equal$simulated_turnout <- predict(model2, newdata = covi_all_equal)

covi_all_equal <- covi_all_equal %>%
  mutate(turnout_diff = simulated_turnout-baseline_turnout)

### INCOME INCREASED BY A FACTOR OF 1.6
income_level_rises <- summary %>%
  mutate(MED_INCOME = MED_INCOME * 1.6)

income_level_rises$simulated_turnout <- predict(model2, newdata = income_level_rises)

income_level_rises <- income_level_rises %>%
  mutate(turnout_diff = simulated_turnout-baseline_turnout)


## building simulation function

## STEPS:
## build function that draws random coefficients for COVI, MED_INCOME, UNEMPLOYED, COLLEGE 
##   per hypothetical situation (income_level_rises, all_covi_equal, free_college, etc.)
## put these random numbers back into model2
## simulate turnout N times per hypothetical
## output: summary table/list containing avg turnout, SD/SE, CI, probability that turnout increases
## need to add code to see increases in other variables

## TEST: creates list of random COVI coefficients drawn from a normal distribution of COVI's
##       accesses the COVI coefficient for the mean and the root of the variance in the model for the SD
coef_list<-rnorm(1000, mean=coef(model2)["UNEMPLOYED"], sd=sqrt(vcov(model2)["UNEMPLOYED", "UNEMPLOYED"]))


#' Simulate voter turnout
#' 
#' @description Creates N simulations of a state-level economic change to measure the average effect 
#' on voter turnout in each state for each election year
#' 
#' @param reg_model Fixed effects model of relationship between state-level Turnout, COVI, 
#' median income, unemployment rate, and educational attainment
#' @param past_data Data-set measuring state-level voting statistics and above economic indicatoris
#' @param n_sim Number of simulations to run
#' @param treatment_var Adjusted treatment variable: MED_INCOME, UNEMPLOYED, COLLEGE
#' @param treatment Numerical, multiplicative adjustment to treatment variable
#' 
#' @result Named list simulations, containing turnout results of all state-year simulations
#' @result Named list turnout_summary, containing average turnout, standard deviation, and 95% confidence interval

simulate_to <- function(reg_model, 
                        past_data, 
                        n_sim, 
                        treatment_var, 
                        treatment) {
  
  ## accesses the coefficient of interest in the regression model
  var_coef <- coef(reg_model)[treatment_var]
  sd_coef <- sqrt(vcov(reg_model)[treatment_var, treatment_var])
    
  ## creates new dataset, including the change in the treatment variable
  new_data <- past_data
  new_data[[treatment_var]] <- new_data[[treatment_var]] * treatment
  
  ## predicts column of new turnout based on treatment
  prediction <- predict(reg_model, newdata = new_data)
  
  ## stores all simulations of treatment variable adjustment, drawing coefficients from its sampling distribution for each simulation
  simulations <- replicate(n_sim, {
    
    random <- rnorm(1, mean = var_coef, sd = sd_coef)
    simulated_turnout <- prediction + (random - var_coef) * new_data[[treatment_var]]
    
    simulated_turnout
  })
  
  ## names all rows and columns
  rownames(simulations)<-paste(past_data$State, past_data$Year, sep = "_")
  colnames(simulations)<-paste0("Simulation_", 1:ncol(simulations))
  
  ## creates data frame of summary statistics of all simulations ran
  turnout_summary<-data.frame(state        = past_data$State,
                              year         = past_data$Year,
                              
                              mean_turnout = rowMeans(simulations),
                              sd_turnout   = apply(simulations, 1, sd),
                              lower_CI     = apply(simulations, 1, quantile, 0.025),
                              upper_CI     = apply(simulations, 1, quantile, 0.975))
   
  return(list(simulations = simulations, turnout_summary = turnout_summary))

}

set.seed(67)

### UNEMPLOYMENT INCREASES BY 3 PERCENT
results<-
simulate_to(reg_model = model2,
                  past_data = summary,
                  n_sim = 5,
                  treatment_var = "UNEMPLOYED",
                  treatment = 1.03)

results$simulations
results$turnout_summary

############################################################################
############################################################################


## Create figures + tables
##
##







