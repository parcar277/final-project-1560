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
           employed = as.numeric(EMPSTAT == 1)) # why did i put this in?
  
  # we use 2019 census data for the 2020 election; switching this to merge dfs properly
  data_clean$YEAR[data_clean$YEAR == 2019] <- 2020
  
  # graphs for sanity check
  # hist(data_clean$AGE)
  # hist(log(data_clean$INCWAGE))
  
  return(data_clean)
}

#' @description adjusts the census data for its survey design
#' 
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
      o <- order(income)
      x <- income[o]
      w <- PERWT[o]
      x[which(cumsum(w) >= sum(w) / 2)[1]] / 1000
    }, .groups = "drop")
  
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


# MAKE THIS MORE DRAFT


#' @description
#' FILL THIS IN
#' @param turnout voting turnout data
#' @return UPDATE THIS
robustness_check <- function(turnout){
  turnout <- turnout %>%
    arrange(State, Year) %>%
    mutate(log_elig = log(VEP))%>%
    group_by(State) %>%
    mutate(covi_lead = lead(COVI), # COVI at the *next* election (placebo timing)
           covi_lag = lag(COVI)) %>%
    ungroup()
  
  m_base <- feols(Turnout ~ COVI | State + Year, 
                  data = turnout, weights = ~VEP, cluster = ~State)
  
  m_no2020 <- feols(Turnout ~ COVI | State + Year, 
                    data = turnout, subset = ~Year != 2020, weights = ~VEP, cluster = ~State)
  
  table <- etable(m_base, m_no2020,
                  headers = c("Weighted", "Weighted, no 2020"))
  
  
  ## Future laws should not change *current* turnout. We include next election's COVI
  ## alongside current COVI. The lead coefficient should be near zero.
  m_lead <- feols(Turnout ~ COVI + covi_lead | State + Year,
                  data = turnout, weights = ~VEP, cluster = ~State)
  summary <- summary(m_lead)
  
  # measures the association between next election's COVI and current election's turnout, 
  # controlling for current COVI and the fixed effects
  
  return(list(table, summary))
}