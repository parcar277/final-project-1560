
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
ddi <- read_ipums_ddi("/Users/juliakostin/Downloads/usa_00003.xml")
data <- read_ipums_micro(ddi)

# clean the census data set
data_clean <- data %>%
  select(-c(SAMPLE, SERIAL, CBSERIAL, HHWT, GQ, PERNUM, PERWT, RACED, EMPSTATD, EDUC)) %>%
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
votes <- read.csv('/Users/juliakostin/Downloads/turnout/voter-turnout-count.csv')
voters <- read.csv('/Users/juliakostin/Downloads/turnout/possible-voter-count.csv')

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
covi <- read_excel("/Users/juliakostin/Desktop/Fall 2026/COVI Values 1996-2024 website.xlsx")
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

# REVIEW THIS!!!
# merge voters and votes for turnout percentage calculations
turnout <- inner_join(voters, votes, by = c("State", "Year"))
turnout <- turnout %>%
  mutate(Turnout = Count / Registered * 100) %>% # percentage of registered voters who voted
  mutate(Registration = Registered/VEP * 100) # percentage of eligible voters who voted


# visualize
ggplot(turnout, aes(x = Year, y = State, fill = Turnout)) +
  geom_tile(color = "white") +
  scale_fill_gradient(low = "white", high = "steelblue") +
  labs(
    title = "Voter Turnout by State Across Presidential Elections",
    x = "Election Year",
    y = NULL,
    fill = "Turnout (%)"
  ) +
  theme_minimal()


turnout <- left_join(turnout, covi, by = c("State", "Year"))


model <- feols(
  Turnout ~ COVI | State + Year,
  data = turnout,
  vcov = ~State
)

summary(model)

model_pooled <- feols(
  Turnout ~ COVI,
  data = turnout,
  vcov = ~State
)

model_state <- feols(
  Turnout ~ COVI | State,
  data = turnout,
  vcov = ~State
)

model_twfe <- feols(
  Turnout ~ COVI | State + Year,
  data = turnout,
  vcov = ~State
)

etable(model_pooled, model_state, model_twfe)

## Data cleaning + merging
## 
##

## Build and check panel
##
##

## Run statistical tests
##
##

## Simulate election.
##
##

## Check robustness
##
##

## Create figures + tables
##
##