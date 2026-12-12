# 1560 Final Project

Project compares voter turnout for the presidential elections from 2008 to 2024 with each state’s election accessibility, using racial demographics, educational attainment, and median income as covariates.

Our Questions:
1. Do you have recommendations about how we can increase modularity?
2. What sorts of tests do you recommend we add?

Data:
All data is in the data folder of this repository. For the census data, please uncomment the code labeled PUBLIC CENSUS DATA LOADING and comment out the PRIVATE CENSUS DATA LOADING. The file is too large to commit to GitHub, so we have uploaded only a subset. 

Files:
main.R contains all the data importation and cleaning. It runs functions that exist in functions.R. Please run functions.R first, and then main.R. The current main outputs come from regression_one(), regression_two(), and robustness_check(). 

Next, please go to election_sim.R and run all that code, including the duplicate importation and cleaning (we are still working on merging). This contains more regression analysis and our simulation code at the end.

We are still working on finalizing up our outputs.
