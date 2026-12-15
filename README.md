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

Outputs:
All outputs can be found in the results folder.