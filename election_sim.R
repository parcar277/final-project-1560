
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
years_census <- c(2008, 2012, 2016, 2019, 2024)
years <- c(2008, 2012, 2016, 2020, 2024)
if (!require("ipumsr")) stop("Reading IPUMS data into R requires the ipumsr package. It can be installed using the following command: install.packages('ipumsr')")
ddi <- read_ipums_ddi("/Users/juliakostin/Downloads/usa_00003.xml")
data <- read_ipums_micro(ddi)
data_clean <- data %>%
  select(-c(SAMPLE, SERIAL, CBSERIAL, HHWT, GQ, PERNUM, PERWT, RACED, EMPSTATD, EDUC)) %>%
  filter(!CITIZEN %in% c(0, 9)) %>%
  filter(!EMPSTAT %in% c(0,9)) %>%
  filter(!EDUCD %in% c(000, 001, 999)) %>%
  filter(SEX != 9) %>%
  filter(STATEFIP < 57) %>%
  filter(YEAR %in% years_census)

data_clean <- data_clean %>%
  filter(CITIZEN %in% c(1,2)) %>%
  filter(between(AGE, 18, 90))

data_clean <- data_clean %>%
  mutate(
    SEX = factor(SEX,
                 levels = c(1, 2),
                 labels = c("Male", "Female")),
    RACE = factor(case_when(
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
    EMPSTAT = factor(EMPSTAT, levels = c(1,2,3), 
                     labels = c("Employed", "Unemployed", "Out of Labor Force")))


sampled_df <- data_clean[sample(nrow(data_clean), size = 10), ]

counts <- data_clean %>%
  group_by(COUNTYFIP, YEAR) %>%
  summarise(eligible = n())

hist(data_clean$AGE)
hist(log(data_clean$INCWAGE))

votes <- read.csv('/Users/juliakostin/Downloads/turnout/voter-turnout-count.csv')
voters <- read.csv('/Users/juliakostin/Downloads/turnout/possible-voter-count.csv')
voters <- voters %>%
  filter(Year %in% years) %>%
  select(-c(VAP, CVAP))

votez <- votes %>%
  filter(Year %in% years) %>%
  filter(Phase == "General") %>%
  filter(Position == "President") %>%
  select(-c(Flag, Phase, Position))

covi <- read_excel("/Users/juliakostin/Desktop/Fall 2026/COVI Values 1996-2024 website.xlsx")
covi <- covi %>%
  filter(year %in% years) %>%
  select(-c(statenu, InitialCOVI, InitialRank))

covi <- covi %>%
  mutate(
    FinalCOVI = coalesce(COVIDCOVI, FinalCOVI),
    FinalRank = coalesce(COVIDRank, FinalRank)
  ) %>%
  select(-c(COVIDCOVI, COVIDRank, COVI2022_IRT, COVI2022_IRTrank))

colnames(covi) <- c("State", "Year", "COVI", "Rank")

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

turnout <- inner_join(voters, votes_2, by = c("State", "Year"))
turnout <- turnout %>%
  mutate(Turnout = Count / Registered * 100) %>%
  mutate(Registration = Registered/VEP * 100)


ggplot(turnout, aes(x = Year, y = State, fill = turnout_pct)) +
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

library(fixest)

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