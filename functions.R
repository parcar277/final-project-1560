
clean_df <- function(voters, votes, covi){
  turnout <- inner_join(voters, votes, by = c("State", "Year"))
  turnout <- turnout %>%
    mutate(Turnout = Count / VEP,
           Registration = Registered/VEP,
           cond_turnout = Count/Registered)
  
  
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
  
  turnout <- left_join(turnout, covi, by = c("State", "Year"))
  return(turnout)
}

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
  models <- etable(
    model,
    m1,
    m_reg,
    m_cond,
    headers = c(
      "Unweighted",
      "Weighted",
      "Registration",
      "Conditional Turnout"),
    fitstat = ~ n + r2 + wr2
  )
  return(models)
}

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
  
  ## An outcome voting laws should NOT affect. A null here supports the design;
  ## a "significant" effect suggests confounding from state-level trends.
  ## Your current data has no ideal placebo, so this uses log(eligible population)
  ## as a default. Better: merge in state-year variables such as median age,
  ## share with a college degree, or median household income, and list them below.
  # placebo_outcomes <- c("log_elig")
  # 
  # placebo_out <- map(placebo_outcomes, \(y) {
  #   feols(as.formula(paste(y, "~ COVI | State + Year")),
  #         data = turnout, weights = ~VEP, cluster = ~State)
  # })
  # names(placebo_out) <- placebo_outcomes
  # etable(placebo_out)
  # 
  ## Future laws should not change *current* turnout. Include next election's COVI
  ## alongside current COVI. The lead coefficient should be near zero.
  m_lead <- feols(Turnout ~ COVI + covi_lead | State + Year,
                  data = turnout, weights = ~VEP, cluster = ~State)
  summary <- summary(m_lead)
  
  # measures the association between next election's COVI and current election's turnout, 
  # controlling for current COVI and the fixed effects
  
  return(list(table, summary))
}
