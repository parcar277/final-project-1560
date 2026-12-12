#' @description clean census data by removing invalid inputs, filtering for
#'  voting-aged citizens, 
#' @param data census dataset
#' @return data_clean
clean_census <- function(data){
  # removes rows that contain census codes for invalid inputs
  data_clean <- data %>%
    select(-c(GQ, RACED, EMPSTATD, EDUCD)) %>%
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
           employed = as.numeric(EMPSTAT == 1), 
           one = 1) # why did i put this in?
  
  # graphs for sanity check
  # hist(data_clean$AGE)
  # hist(log(data_clean$INCWAGE))
  
  return(data_clean)
}

#' @description adjusts the census data for its survey design
#' 
estimate_sample <- function(census){
  # creates survey and cluster ids
  census <- census %>%
    mutate(strata_id = interaction(SAMPLE, STRATA, drop = TRUE),
           cluster_id = interaction(SAMPLE, CLUSTER, drop = TRUE))
  
  # what does this do
  options(survey.lonely.psu = "adjust")
  
  # get good description of this
  census_design <- svydesign(ids = ~cluster_id, strata = ~strata_id,
                             weights = ~PERWT, data = census, nest = TRUE)
  
  # get good description of this
  demo_state <- svyby(~white + black + other_race + female + college + employed, ~state + YEAR,
    design = census_design, FUN = svymean, na.rm = TRUE, vartype = NULL)
  
  # get good description of this
  demo_state <- as.data.frame(demo_state) %>%
    mutate(across(c(white, black, other_race, female, college, employed), ~ .x * 100)) %>%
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
  # join voters and votes
  turnout <- inner_join(voters, votes, by = c("State", "Year"))
  # calculate relevant metrics where VEP stands for Voting Eligible Population
  turnout <- turnout %>%
    mutate(Turnout = Count / VEP, 
           Registration = Registered/VEP,
           cond_turnout = Count/Registered)
  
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
  
  # merge turnout data with cost of voting data
  turnout <- left_join(turnout, covi, by = c("State", "Year"))
  # return final combined data
  return(turnout)
}

#' @description FILL THIS IN
#' @param turnout turnout dataframe made in clean_df()
#' @return UPDATE THIS
regression_one <- function(turnout){
  # baseline model of turnout and COVI with state and year fixed effects and state clustered error
  model <- feols(Turnout ~ COVI | State + Year, 
                 data = turnout, vcov = ~State)
  # What is the relationship between voting accessibility and turnout when 
  # treating every state-year observation equally?
  
  # observations are weighted by voting aged population
  # relationship between voting accessibility and turnout when giving more weight 
  # to state-year observations with larger eligible voting populations?
  m1 <- feols(Turnout ~ COVI | State + Year,
              data = turnout, weights = ~VEP, cluster = ~State)

  # effect of COVI on the registration rate
  # is voting accessibility associated with the percentage of eligible voters 
  # who register to vote?
  m_reg  <- feols(Registration ~ COVI | State + Year, 
                  data = turnout, weights = ~VEP, cluster = ~State)
  
  # effect of COVI on conditional turnout (votes / registered)
  # is voting accessibility associated with the percentage of registered voters who actually vote?
  m_cond <- feols(cond_turnout ~ COVI | State + Year, 
                  data = turnout, weights = ~VEP, cluster = ~State)
  
  # effect of COVI and registration rate combined on turnout
  # is voting accessibility associated with overall turnout, even after accounting 
  # for differences in registration rates?
  # m_full <- feols(Turnout ~ COVI + reg_rate | State + Year, 
  #                 data = turnout, weights = ~VEP, cluster = ~State)
  
  # minimum detectable effect - how large an effect would need to be for your regression to detect it 
  mde <- 2.8 * se(model)["COVI"]
  mde * sd(turnout$COVI)
  # an approximate minimum detectable effect of 0.58% in voter turnout for 
  # a one-standard-deviation change in voting accessibility (COVI).
  models <- etable(model, m1, m_reg,m_cond,
    headers = c("Unweighted", "Weighted","Registration","Conditional Turnout"),
    fitstat = ~ n + r2 + wr2)
  return(models)
}

# MAKE THIS MORE DRAFT

#' @description
#' FILL THIS IN LATER
#' @param turnout_full data frame with voting and census data
#' @return UPDATE THIS
regression_two <- function(turnout_full){
  # Baseline
  m_base <- feols(Turnout ~ COVI | State + Year, 
                  data = turnout_full, weights = ~VEP,cluster = ~State)
  
  # Add race and sex
  m_demo1 <- feols(Turnout ~ COVI + black + female | State + Year,
                   data = turnout_full, weights = ~VEP, cluster = ~State)
  
  # Add all demographic controls
  m_demo2 <- feols(Turnout ~ COVI + black + female + college + employed | State + Year,
      data = turnout_full, weights = ~VEP, cluster = ~State)
  
  etable(m_base, m_demo1, m_demo2,
    headers = c("Baseline", "Race & Sex", "All Demographics"))
  
  # - Black population share: Negative and statistically significant at the 5% level.
  # - Other-race population share: Negative and marginally significant in both models.
  # - Female population share: Essentially zero and not statistically significant.
  # - College attainment: Essentially zero and not statistically significant.
  # - Employment: Small positive coefficient and not statistically significant.
  
  # within R-square increases mostly in m_demo1; colelge attainment has minimal impact
}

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
