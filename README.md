# Final Exit Project Replication Package
Before running the script, set the working directory to the folder that contains Final_Exit_Project, not the code folder.
## Project title
Shadow Economic Activity and Macroeconomic Shocks in Developing Countries

## Project description
This project replicates the logic of Abdel-Latif, Ouattara, and Murphy (2017) by constructing a proxy for shadow economic activity using an MTA-style measurement step and estimating dynamic responses to an overlapping macroeconomic shock index using VAR methods.

## Data source
Data are collected from the World Development Indicators using the WDI package in R.

## Sample
The sample includes 10 developing countries observed annually from 2000 to 2023. The countries are India, Pakistan, Bangladesh, Sri Lanka, Nepal, Indonesia, Philippines, Vietnam, Egypt, and Morocco.

## Main variables
- real_gdp: GDP in constant 2015 US dollars
- gdp_growth: Annual GDP growth rate
- industry_share: Industry value added as percent of GDP
- inflation: Consumer price inflation
- electricity_pc: Electric power consumption per capita
- trade_open: Trade as percent of GDP
- shadow_proxy: Baseline MTA-style residual proxy for shadow economic activity
- shock_index: Overlapping macroeconomic shock index

## Methodology
1. Pull country-year data from the World Development Indicators.
2. Construct electricity growth from electric power consumption per capita.
3. Estimate an MTA-style measurement model and save residuals as the shadow activity proxy.
4. Construct an overlapping shock index using financial crisis, COVID, inflation shock, and GDP contraction indicators.
5. Estimate a VAR(1) model using shadow activity, GDP growth, and the shock index.
6. Generate impulse response functions with 95 percent bootstrap confidence intervals.
7. Conduct two robustness checks: an alternative shock index and an alternative measurement model including trade openness.
8.An additional standardized panel VAR extension is estimated using the full country-year panel to preserve country-level variation.
## Folder structure
- data/: Cleaned datasets used for analysis
- figures/: IRF and shock index figures
- tables/: Descriptive statistics, model outputs, lag selection, stability checks, and variable dictionary
- code/: R code file for the full project

## How to run
Open the R script and run it from top to bottom. The script downloads data, constructs variables, estimates models, and saves all outputs into the Final_Exit_Project folder.

## Required R packages
WDI, dplyr, tidyr, ggplot2, plm, vars, readr, tseries, panelvar
## Notes
The baseline VAR uses one lag because AIC, HQ, SC, and FPE select lag 1. Stability checks show all roots are below one in modulus.
