#' @description clean census data by removing invalid inputs, filtering for
#'  voting-aged citizens, 
#' @param data census dataset
#' @return data_clean
clean_census <- function(data){
  # removes rows that contain census codes for invalid inputs
  data_clean <- data %>%
    select(-c(SERIAL, CBSERIAL, HHWT, GQ, RACED, EMPSTATD, EDUCD)) %>%
    filter(!CITIZEN %in% c(0, 9), 
           !EMPSTAT %in% c(0,9),
           !EDUC %in% c(00, 99),
           SEX != 9,
           RACE %in% 1:9,
           STATEFIP < 57,
           YEAR %in% years_census)
  
  # adjusts for only voting aged citizens under 90 (most reliable data)
  data_clean <- data_clean %>%
    filter(CITIZEN %in% c(1,2),
           between(AGE, 18, 90)) 
  
  state_abbr <- c(
    "1" = "AL", "2" = "AK", "4" = "AZ", "5" = "AR", "6" = "CA", "8" = "CO",
    "9" = "CT", "10" = "DE", "11" = "DC", "12" = "FL", "13" = "GA", "15" = "HI",
    "16" = "ID", "17" = "IL", "18" = "IN", "19" = "IA", "20" = "KS", "21" = "KY",
    "22" = "LA", "23" = "ME", "24" = "MD", "25" = "MA", "26" = "MI", "27" = "MN",
    "28" = "MS", "29" = "MO", "30" = "MT", "31" = "NE", "32" = "NV", "33" = "NH",
    "34" = "NJ", "35" = "NM", "36" = "NY", "37" = "NC", "38" = "ND", "39" = "OH",
    "40" = "OK", "41" = "OR", "42" = "PA", "44" = "RI", "45" = "SC", "46" = "SD",
    "47" = "TN", "48" = "TX", "49" = "UT", "50" = "VT", "51" = "VA", "53" = "WA",
    "54" = "WV", "55" = "WI", "56" = "WY")
  
  # replaces state codes with abbreviations for later merging
  data_clean <- data_clean %>%
    mutate(state = unname(state_abbr[as.character(STATEFIP)])) %>%
    filter(state!= "DC")
  
  # converts columns into variables for future regression
  data_clean <- data_clean %>%
    mutate(income = if_else(INCWAGE == 9999999, NA_real_, as.numeric(INCWAGE)),
           female = as.numeric(SEX == 2),
           white = as.numeric(RACE == 1),
           black = as.numeric(RACE == 2),
           other_race = as.numeric(!RACE %in% c(1, 2)),
           college  = as.numeric(EDUC >= 10),
           employed = as.numeric(EMPSTAT == 1))
  
  # we use 2019 census data for the 2020 election; switching this to merge dfs properly
  data_clean$YEAR[data_clean$YEAR == 2019] <- 2020
  
  return(data_clean)
}

#' @description adjusts the census data for its survey design
#'    calculates the adjusted means for all key variables for each-state year
#'    and weighted median for income
#' @param census dataset
#' @return survey-design adjusted census data with one row for each state-year
estimate_sample <- function(census){
  options(survey.lonely.psu = "adjust")
  # creates survey and cluster ids
  census <- census %>%
    mutate(strata_id = interaction(SAMPLE, STRATA, drop = TRUE),
           cluster_id = interaction(SAMPLE, CLUSTER, drop = TRUE))
  
  # creates the survey design
  census_design <- svydesign(ids = ~cluster_id, strata = ~strata_id,
                             weights = ~PERWT, data = census, nest = TRUE)
  
  # calculates state-year demographics
  demo_state <- svyby(~white + black + other_race + female + college + employed, ~state + YEAR,
    design = census_design, FUN = svymean, na.rm = TRUE, vartype = NULL)
  
  # converts results into regular data frame
  demo_state <- as.data.frame(demo_state) %>%
    mutate(across(c(white, black, other_race, female, college, employed), ~ .x * 100))
  
  # calculate weighted median income
  med_income <- data_clean %>%
    filter(!is.na(income), income >0, !is.na(PERWT)) %>%
    group_by(state, YEAR) %>%
    summarise(med_income = {
      o <- order(income) # order income to identify point where cumulative weight reaches 50%
      x <- income[o] # apply order to states
      w <- PERWT[o] # apply order weights
      x[which(cumsum(w) >= sum(w) / 2)[1]] / 1000
    }, .groups = "drop")
  # finds where cumulative weight is at least half of the total and selects the first qualifying observation
  
  # adds median income to final data set
  demo_state <- demo_state %>%
    left_join(med_income, by = c("state", "YEAR")) %>%
    rename(State = state, Year = YEAR)
  
  return(demo_state)
}

#' @description clean and merge voting data frames, calculate turnout, registration
#' rates, and conditional turnout 
#' 
#' @param voters data frame with eligible and registered voters by state
#' @param votes data frame with number of votes cast per state per election
#' @param covi data frame with cost of voting score per state per election
#' @return return clean merged data frame
clean_df <- function(voters, votes, covi){
  votes <- votes %>%
    filter(Year %in% years,  # only keep 5 target years
           Phase == "General", 
           Position == "President") %>% 
    select(-c(Flag, Phase, Position)) 
  
  voters <- voters %>%
    filter(Year %in% years) %>% # only keep our 5 target years
    select(-c(VAP, CVAP))
  
  # join voters and votes
  turnout <- inner_join(voters, votes, by = c("State", "Year"))
  # calculate relevant metrics where VEP stands for Voting Eligible Population
  turnout <- turnout %>%
    mutate(Turnout = Count / VEP * 100, 
           Registration = Registered/VEP * 100,
           cond_turnout = Count/Registered * 100)
  
  # recode states for merging
  turnout <- turnout %>%
    mutate(State = recode(State,
                          "Alabama" = "AL", "Alaska" = "AK", "Arizona" = "AZ",
                          "Arkansas" = "AR", "California" = "CA", "Colorado" = "CO",
                          "Connecticut" = "CT", "Delaware" = "DE", "District of Columbia" = "DC",
                          "Florida" = "FL", "Georgia" = "GA", "Hawaii" = "HI",
                          "Idaho" = "ID", "Illinois" = "IL", "Indiana" = "IN", 
                          "Iowa" = "IA", "Kansas" = "KS", "Kentucky" = "KY",
                          "Louisiana" = "LA", "Maine" = "ME", "Maryland" = "MD",
                          "Massachusetts" = "MA", "Michigan" = "MI", "Minnesota" = "MN",
                          "Mississippi" = "MS", "Missouri" = "MO", "Montana" = "MT",
                          "Nebraska" = "NE", "Nevada" = "NV", "New Hampshire" = "NH",
                          "New Jersey" = "NJ", "New Mexico" = "NM", "New York" = "NY",
                          "North Carolina" = "NC", "North Dakota" = "ND", "Ohio" = "OH",
                          "Oklahoma" = "OK", "Oregon" = "OR", "Pennsylvania" = "PA",
                          "Rhode Island" = "RI", "South Carolina" = "SC", "South Dakota" = "SD",
                          "Tennessee" = "TN", "Texas" = "TX", "Utah" = "UT",
                          "Vermont" = "VT", "Virginia" = "VA", "Washington" = "WA",
                          "West Virginia" = "WV", "Wisconsin" = "WI", "Wyoming" = "WY"))
  
  covi <- covi %>%
    filter(year %in% years) %>% # only keep 5 target years
    mutate(FinalCOVI = coalesce(COVIDCOVI, FinalCOVI)) %>%
    select(-c( statenu, FinalRank, InitialCOVI, InitialRank, COVIDCOVI, COVIDRank, COVI2022_IRT, 
               COVI2022_IRTrank)) 
  colnames(covi) <- c("State", "Year", "COVI")
  
  # merge turnout data with cost of voting data
  turnout <- left_join(turnout, covi, by = c("State", "Year"))
  
  return(turnout)
}


#' @description Robustness checks for the COVI-turnout relationship (all models
#' VEP-weighted, with state and year fixed effects and state-clustered errors):
#'  1. baseline
#'  2. baseline without the COVID election year
#'  3. baseline on the lead-COVI sample (so models 3 and 4 are comparable)
#'  4. placebo: adds next election's COVI. Future rules shouldn't change current
#'     turnout, so its coefficient should be near zero
#'  5. placebo again, dropping the election just before the COVID year, whose
#'     "next" COVI is the COVID-adjusted score
#' @param turnout data frame with State, Year, Turnout, COVI, VEP
#' @param step    years between elections (4 for presidential)
#' @param covid_year election year whose COVI reflects COVID adjustments
#' @return list with `models` and `table`
robustness_check <- function(turnout, step = 4, covid_year = 2020) {
  
  turnout <- turnout %>%
    arrange(State, Year) %>%
    group_by(State) %>%
    mutate(covi_lead = if_else(lead(Year) == Year + step, lead(COVI), NA_real_)) %>%
    ungroup()
  
  lead_sample <- filter(turnout, !is.na(covi_lead))
  ## Future laws should not change *current* turnout. 
  # Include next election's COVI should get a coefficient near zero
  
  models <- list(
    "Base" = fit_twfe("Turnout", "COVI", turnout, weights = ~VEP),
    "No 2020" = fit_twfe("Turnout", "COVI", filter(turnout, Year != covid_year),
                                     weights = ~VEP),
    "Base (lead sample)"  = fit_twfe("Turnout", "COVI", lead_sample, weights = ~VEP),
    "Leading COVI"        = fit_twfe("Turnout", "COVI + covi_lead", lead_sample, weights = ~VEP),
    "Leading, no pre-COVID" = fit_twfe("Turnout", "COVI + covi_lead",
                                       filter(lead_sample, Year != covid_year - step),
                                       weights = ~VEP)
  )
  
  list(models = models,
       table  = etable(models, headers = names(models), fitstat = ~ n + r2 + wr2))
}
