library(dplyr)
library(tidyverse)
install.packages("ipumsr")
library(ipumsr)
install.packages("readxl")
library(readxl)
library(ggplot2)
library(fixest)
library(ipumsr)
library(survey)

# MAKE THIS WORK :)
# source("functions.R")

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

# clean census data - function in functions.R
data_clean <- clean_census(subset_df)
# makes adjusts for survey design - TAKES A VERY LONG TIME; RUN ONLY ONCE
demo_state <- estimate_sample(data_clean)

# load voting data
votes <- read.csv('data/voter-turnout-count.csv')
# clean voting data
votes <- votes %>%
  filter(Year %in% years,  # only keep 5 target years
         Phase == "General",  # only keep general elections
         Position == "President") %>% # only keep presidential elections
  select(-c(Flag, Phase, Position)) # drop extra variables 

# load eligible voters data
voters <- read.csv('data/possible-voter-count.csv')
# clean eligibility data
voters <- voters %>%
  filter(Year %in% years) %>% # only keep our 5 target years
  select(-c(VAP, CVAP)) # drop unnecessary variables

# import cost of voting data
covi <- read_excel("data/COVI Values 1996-2024 website.xlsx")
# clean cost of voting data
covi <- covi %>%
  filter(year %in% years) %>% # only keep 5 target years
  # for the 2020 election, use the COVID values currently stored in a different column
  mutate(FinalCOVI = coalesce(COVIDCOVI, FinalCOVI),
    FinalRank = coalesce(COVIDRank, FinalRank)) %>%
  select(-c( statenu, InitialCOVI, InitialRank, COVIDCOVI, COVIDRank, COVI2022_IRT, 
             COVI2022_IRTrank)) # drop extra columns
colnames(covi) <- c("State", "Year", "COVI", "Rank") # rename columns for cleanliness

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

# CHECK THE OUTPUT OF THIS; I STILL THINK I WANT TO ACCESS THE ACTUAL MODELS
# ALSO NEED TO STORE OUTPUTS
# run the first panel regression on turnout data; outputs a table comparing models
regression_one(turnout)

# we use 2019 census data for the 2020 election; switching this to merge dfs properly
demo_state$Year[demo_state$Year == 2019] <- 2020
# merge the data frames
turnout_full <- turnout %>%
  left_join(demo_state, by = c("State", "Year"))
# check merge worked properly --> TURN THIS INTO STOP IF NOT
colSums(is.na(turnout_full[, c("white", "black", "other_race", "female", "college", "employed")]))

# CHECK THE OUTPUT OF THIS; I STILL THINK I WANT TO ACCESS THE ACTUAL MODELS
# ALSO NEED TO STORE OUTPUTS
# run the second panel regression on the turnout data with the census data
regression_two(turnout_full)



# SIMULATION CODE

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
            HS_OR_LESS = ( sum(EDUCD == "HS" | EDUCD == "Less than HS") ) / (sum(!is.na(EDUCD))),
            UNEMPLOYED = ( sum(EMPSTAT == "Unemployed")) / (sum(!is.na(EMPSTAT))),
            MED_INCOME = median(INCWAGE[!is.na(INCWAGE) & INCWAGE > 0]))  ## mean seems really low

summary <- left_join(summary, turnout, by = c("State", "Year"))

summary <- summary %>% 
  filter(State != "District of Columbia")

## linear model regressing turnout on COVI score + economic indicator variables
model2 <- lm(
  Turnout ~ COVI + MED_INCOME + UNEMPLOYED + HS_OR_LESS + factor(State) + factor(Year),
  data = summary
)

## predict function predicts turnout based on coefficients of above linear model
summary$baseline_turnout <- predict(model2, newdata = summary)

### ADD 1 TO COVI SCORE
covi_plus_one <- summary %>%
  mutate(COVI = COVI + 1)

covi_plus_one$simulated_turnout <- predict(model2, newdata = covi_plus_one)

covi_plus_one <- covi_plus_one %>%
  mutate(turnout_diff = simulated_turnout-baseline_turnout)

#### ALL COVI SCORES EQUAL
covi_all_equal <- summary %>%
  mutate(COVI = 2.2)

covi_all_equal$simulated_turnout <- predict(model2, newdata = covi_all_equal)

covi_all_equal <- covi_all_equal %>%
  mutate(turnout_diff = simulated_turnout-baseline_turnout)

#### INCOME INCREASED BY A FACTOR OF 1.6
income_level_rises <- summary %>%
  mutate(MED_INCOME = MED_INCOME * 1.6)

income_level_rises$simulated_turnout <- predict(model2, newdata = income_level_rises)

income_level_rises <- income_level_rises %>%
  mutate(turnout_diff = simulated_turnout-baseline_turnout)