# 1560 Final Project

Project compares voter turnout for the presidential elections from 2008 to 2024 with each state’s election accessibility, using sex, race, educational attainment, employment status, and median income as covariates.

Data:
All data is in the data folder of this repository. 
demo-state contains the fully processed census data (cleaned and adjusted for survey design). The full census data was too large, but we also included a subset called census.csv. 

Files:
clean_functions.R contains functions that clean and merge the provided datasets and adjusts the census for survey design.
regression-functions.R contains functions that run regression analysis, makes predictions, and checks the robustness of the data.
simulation.R contains the simulation function.
main.R contains the full script.
tests.R contains the tests for this project. 

How to Run:
Running source("main.R") will provide all necessary outputs.
tests.R should be run separately in the same manner.

Organization:
main.R contains the following segments:
1. Importation, Cleaning, and Merging of Data
2. Exploratory Data Analysis: Heatmap of relative voter turnout, scatterplots of change in COVI, 
  and robustness check (COVID impact and placebo test)
4. Simple Regression: Table of four two-way fixed effects (state and year) models that 
  compares the three dependent variables with COVI
  weighted conditional registration vs. COVI
5. Full Regression: Two-way fixed effect models weighted by VEP of the three outcome variables 
  using the census data as covariates (sex, race, educational attainment, employment status, and median income)
6. Counterfactuals
7. Simulation: one simulation on all states, and one simulation on two states.

Outputs:
All outputs can be found in the results folder.

Group Work:
We both decided to use political data. Julia found the cost of voting rankings, and Paris found the election turnout datasets and the census data. Julia thought of fitting fixed effect regression models, while Paris worked on simulating election outputs. All other tasks were jointly completed.
