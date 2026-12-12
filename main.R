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

source("functions.R")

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
# subset_df <- data[sample(nrow(data), size = 10000), ]


# PUBLIC CENSUS DATA LOADING: USE THIS IF YOU ARE NOT PARIS OR JULIA
# data <- read.csv('data/census.csv')

# clean census data - function in functions.R
data_clean <- clean_census(data)
# makes adjusts for survey design - TAKES A VERY LONG TIME; RUN ONLY ONCE
demo_state <- estimate_sample(data_clean)

# load voting data
votes <- read.csv('data/voter-turnout-count.csv')
# clean voting data
voters <- voters %>%
  filter(Year %in% years) %>% # only keep our 5 target years
  select(-c(VAP, CVAP)) # drop unnecessary variables

# load eligible voters data
voters <- read.csv('data/possible-voter-count.csv')
# clean eligibility data
votes <- votes %>%
  filter(Year %in% years,  # only keep 5 target years
         Phase == "General",  # only keep general elections
         Position == "President") %>% # only keep presidential elections
  select(-c(Flag, Phase, Position)) # drop extra variables 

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

