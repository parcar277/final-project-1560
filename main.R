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


years_census <- c(2008, 2012, 2016, 2019, 2024)
years <- c(2008, 2012, 2016, 2020, 2024)

# replace file name
if (!require("ipumsr")) stop("Reading IPUMS data into R requires the ipumsr package. It can be installed using the following command: install.packages('ipumsr')")
ddi <- read_ipums_ddi("/Users/juliakostin/Downloads/usa_00003.xml")
data <- read_ipums_micro(ddi)

data_clean <- clean_census(data)

# replace file names
votes <- read.csv('/Users/juliakostin/Downloads/turnout/voter-turnout-count.csv')
voters <- read.csv('/Users/juliakostin/Downloads/turnout/possible-voter-count.csv')

voters <- voters %>%
  filter(Year %in% years) %>%
  select(-c(VAP, CVAP))

votes <- votes %>%
  filter(Year %in% years) %>%
  filter(Phase == "General") %>%
  filter(Position == "President") %>%
  select(-c(Flag, Phase, Position))

# replace file name
covi <- read_excel("/Users/juliakostin/Desktop/Fall 2026/COVI Values 1996-2024 website.xlsx")
covi <- covi %>%
  filter(year %in% years) %>%
  select(-c(statenu, InitialCOVI, InitialRank)) %>%
  mutate(
    FinalCOVI = coalesce(COVIDCOVI, FinalCOVI),
    FinalRank = coalesce(COVIDRank, FinalRank)
  ) %>%
  select(-c(COVIDCOVI, COVIDRank, COVI2022_IRT, COVI2022_IRTrank))
colnames(covi) <- c("State", "Year", "COVI", "Rank")

turnout <- clean_df(voters, votes, covi)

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

models <- regression_one(turnout)
models

# we use 2019 census data for the 2020 election; switching this to join properly
demo_state$Year[demo_state$Year == 2019] <- 2020

turnout_full <- turnout %>%
  left_join(demo_state, by = c("State", "Year"))

colSums(is.na(turnout_full[, c("white", "black", "other_race", "female", "college", "employed")]))

regression_two(turnout_full)

