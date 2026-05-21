############################################################
# Final Exit Project
# Shadow Economic Activity and Macroeconomic Shocks
# Step 1: Load packages and pull WDI data
############################################################

# Install packages if needed
install.packages(c("WDI", "dplyr", "tidyr", "ggplot2", "plm", "vars", "readr"))

# Load packages
library(WDI)
library(dplyr)
library(tidyr)
library(ggplot2)
library(plm)
library(vars)
library(readr)

############################################################
# Define countries and years
############################################################

countries <- c(
  "IND",  # India
  "PAK",  # Pakistan
  "BGD",  # Bangladesh
  "LKA",  # Sri Lanka
  "NPL",  # Nepal
  "IDN",  # Indonesia
  "PHL",  # Philippines
  "VNM",  # Vietnam
  "EGY",  # Egypt
  "MAR"   # Morocco
)

start_year <- 2000
end_year <- 2023

############################################################
# Define WDI indicators
############################################################

indicators <- c(
  real_gdp = "NY.GDP.MKTP.KD",
  gdp_growth = "NY.GDP.MKTP.KD.ZG",
  industry_share = "NV.IND.TOTL.ZS",
  inflation = "FP.CPI.TOTL.ZG",
  trade_open = "NE.TRD.GNFS.ZS"
)

############################################################
# Pull data from World Development Indicators
############################################################

wdi_raw <- WDI(
  country = countries,
  indicator = indicators,
  start = start_year,
  end = end_year,
  extra = TRUE
)

############################################################
# View the data
############################################################

head(wdi_raw)
str(wdi_raw)
summary(wdi_raw)

############################################################
# Pull electricity data separately because WDI timed out
############################################################

electricity_raw <- WDI(
  country = countries,
  indicator = c(electricity_pc = "EG.USE.ELEC.KH.PC"),
  start = start_year,
  end = end_year,
  extra = FALSE
)

head(electricity_raw)
summary(electricity_raw)

############################################################
# Merge electricity data back into main WDI dataset
############################################################

wdi_raw <- wdi_raw %>%
  left_join(
    electricity_raw %>% dplyr::select(iso3c, year, electricity_pc),
    by = c("iso3c", "year")
  )

summary(wdi_raw$electricity_pc)

############################################################
# Step 2: Clean and organize WDI dataset
############################################################

project_data <- wdi_raw %>%
  dplyr::select(
    country,
    iso3c,
    year,
    real_gdp,
    gdp_growth,
    industry_share,
    inflation,
    electricity_pc,
    trade_open
  ) %>%
  arrange(iso3c, year)

# Check structure
str(project_data)

# Check first rows
head(project_data)

# Check missing values by variable
colSums(is.na(project_data))

############################################################
# Step 3: Create electricity growth variable
############################################################

project_data <- project_data %>%
  group_by(iso3c) %>%
  arrange(year, .by_group = TRUE) %>%
  mutate(
    electricity_growth = 100 * (log(electricity_pc) - log(dplyr::lag(electricity_pc))),
    log_real_gdp = log(real_gdp)
  ) %>%
  ungroup()

# Check new variable
summary(project_data$electricity_growth)

# Check missing values again
colSums(is.na(project_data))

############################################################
# Step 4: MTA-style measurement model
# Create shadow activity proxy
############################################################

# Use observations where electricity growth is available
measurement_data <- project_data %>%
  filter(!is.na(electricity_growth))

# Estimate MTA-style model
mta_model <- lm(
  electricity_growth ~ inflation + industry_share + factor(iso3c),
  data = measurement_data
)

# View model results
summary(mta_model)

# Save residuals as shadow activity proxy
measurement_data$shadow_proxy <- residuals(mta_model)

# Merge shadow proxy back into project_data
project_data <- project_data %>%
  left_join(
    measurement_data %>% dplyr::select(iso3c, year, shadow_proxy),
    by = c("iso3c", "year")
  )

# Check shadow proxy
summary(project_data$shadow_proxy)

# Check missing values
colSums(is.na(project_data))

############################################################
# Step 5: Create overlapping macroeconomic shock index
############################################################

project_data <- project_data %>%
  group_by(iso3c) %>%
  mutate(
    inflation_threshold = quantile(inflation, 0.75, na.rm = TRUE),
    financial_crisis = ifelse(year %in% c(2008, 2009), 1, 0),
    covid_shock = ifelse(year %in% c(2020, 2021), 1, 0),
    inflation_shock = ifelse(inflation > inflation_threshold, 1, 0),
    gdp_contraction = ifelse(gdp_growth < 0, 1, 0),
    shock_index = (
      financial_crisis +
        covid_shock +
        inflation_shock +
        gdp_contraction
    ) / 4
  ) %>%
  ungroup()

# Check shock variables
summary(project_data$shock_index)

# Frequency table of shock index values
table(project_data$shock_index)

# View selected columns
project_data %>%
  dplyr::select(
    country,
    year,
    financial_crisis,
    covid_shock,
    inflation_shock,
    gdp_contraction,
    shock_index
  ) %>%
  head(30)

############################################################
# Step 6: Create final analysis dataset for VAR
############################################################

analysis_data <- project_data %>%
  filter(
    !is.na(shadow_proxy),
    !is.na(gdp_growth),
    !is.na(shock_index)
  ) %>%
  arrange(iso3c, year)

# Check final dataset size
dim(analysis_data)

# Check missing values
colSums(is.na(analysis_data))

# View first rows
head(analysis_data)

############################################################
# Step 7: Create pooled yearly dataset for VAR
############################################################

var_data <- analysis_data %>%
  group_by(year) %>%
  summarise(
    shadow_proxy = mean(shadow_proxy, na.rm = TRUE),
    gdp_growth = mean(gdp_growth, na.rm = TRUE),
    shock_index = mean(shock_index, na.rm = TRUE)
  ) %>%
  ungroup() %>%
  arrange(year)

# View VAR dataset
print(var_data)

# Check size
dim(var_data)

# Check missing values
colSums(is.na(var_data))

############################################################
# Step 8: Choose VAR lag length
############################################################

# Keep only VAR variables
var_model_data <- var_data %>%
  dplyr::select(shadow_proxy, gdp_growth, shock_index)

# Choose lag length using information criteria
lag_selection <- VARselect(
  var_model_data,
  lag.max = 3,
  type = "const"
)

# View lag selection results
lag_selection

############################################################
# Step 9: Estimate VAR(1) model
############################################################

var_model <- VAR(
  var_model_data,
  p = 1,
  type = "const"
)

# View VAR results
summary(var_model)

############################################################
# Step 10: VAR stability check
############################################################

# Check roots
roots(var_model)

# Plot stability roots
plot(roots(var_model))

############################################################
# Step 11: Impulse response functions
############################################################

# IRF of shadow proxy and GDP growth to shock index
irf_results <- irf(
  var_model,
  impulse = "shock_index",
  response = c("shadow_proxy", "gdp_growth"),
  n.ahead = 10,
  boot = TRUE,
  ci = 0.95,
  runs = 1000
)

# Plot IRFs
plot(irf_results)

############################################################
# Step 12: Save IRF plot
############################################################

png("irf_shock_index.png", width = 900, height = 800)

plot(irf_results)

dev.off()
getwd()

############################################################
# Step 13: Save cleaned datasets
############################################################

write_csv(project_data, "project_data_clean.csv")
write_csv(analysis_data, "analysis_data_var.csv")
write_csv(var_data, "pooled_yearly_var_data.csv")

list.files()

############################################################
# Step 14: Create project folders and save outputs neatly
############################################################

dir.create("Final_Exit_Project", showWarnings = FALSE)
dir.create("Final_Exit_Project/data", showWarnings = FALSE)
dir.create("Final_Exit_Project/figures", showWarnings = FALSE)
dir.create("Final_Exit_Project/tables", showWarnings = FALSE)
dir.create("Final_Exit_Project/code", showWarnings = FALSE)

# Save datasets into data folder
write_csv(project_data, "Final_Exit_Project/data/project_data_clean.csv")
write_csv(analysis_data, "Final_Exit_Project/data/analysis_data_var.csv")
write_csv(var_data, "Final_Exit_Project/data/pooled_yearly_var_data.csv")

# Save IRF plot into figures folder
png("Final_Exit_Project/figures/irf_shock_index.png", width = 900, height = 800)
plot(irf_results)
dev.off()

# Check project folder contents
list.files("Final_Exit_Project", recursive = TRUE)

############################################################
# Step 15: Descriptive statistics table
############################################################

descriptive_stats <- analysis_data %>%
  dplyr::select(
    shadow_proxy,
    electricity_growth,
    gdp_growth,
    shock_index,
    inflation,
    industry_share,
    electricity_pc,
    trade_open
  ) %>%
  summarise(
    across(
      everything(),
      list(
        n = ~sum(!is.na(.)),
        mean = ~mean(., na.rm = TRUE),
        sd = ~sd(., na.rm = TRUE),
        min = ~min(., na.rm = TRUE),
        max = ~max(., na.rm = TRUE)
      )
    )
  )

# Convert wide table into cleaner format
descriptive_stats_clean <- descriptive_stats %>%
  pivot_longer(
    cols = everything(),
    names_to = c("variable", ".value"),
    names_pattern = "(.+)_(n|mean|sd|min|max)"
  )

# View table
print(descriptive_stats_clean)

# Save table
write_csv(
  descriptive_stats_clean,
  "Final_Exit_Project/tables/descriptive_statistics.csv"
)

# Check files again
list.files("Final_Exit_Project", recursive = TRUE)

############################################################
# Step 16: Save VAR lag selection table
############################################################

lag_table <- as.data.frame(lag_selection$criteria)

lag_table$criterion <- rownames(lag_table)

lag_table <- lag_table %>%
  dplyr::select(criterion, everything())

# Rename lag columns
colnames(lag_table) <- c("criterion", "lag_1", "lag_2", "lag_3")

# View table
print(lag_table)

# Save table
write_csv(
  lag_table,
  "Final_Exit_Project/tables/var_lag_selection.csv"
)

# Check files
list.files("Final_Exit_Project/tables")
print(lag_table)

############################################################
# Step 17: Save VAR stability results
############################################################

stability_table <- data.frame(
  root_number = 1:length(roots(var_model)),
  root_value = roots(var_model),
  stable = roots(var_model) < 1
)

# View table
print(stability_table)

# Save table
write_csv(
  stability_table,
  "Final_Exit_Project/tables/var_stability_roots.csv"
)

# Check table files
list.files("Final_Exit_Project/tables")
print(stability_table)

############################################################
# Step 18: Save MTA measurement model summary
############################################################

capture.output(
  summary(mta_model),
  file = "Final_Exit_Project/tables/mta_measurement_model.txt"
)

# Check table files
list.files("Final_Exit_Project/tables")

############################################################
# Step 19: Save VAR model summary
############################################################

capture.output(
  summary(var_model),
  file = "Final_Exit_Project/tables/var_model_summary.txt"
)

# Check table files
list.files("Final_Exit_Project/tables")

############################################################
# Step 20: Plot shock index over time
############################################################

shock_plot <- ggplot(var_data, aes(x = year, y = shock_index)) +
  geom_line(linewidth = 1) +
  geom_point(size = 2) +
  labs(
    title = "Overlapping Macroeconomic Shock Index, 2001–2023",
    x = "Year",
    y = "Shock Index"
  ) +
  theme_minimal()

# Show plot
print(shock_plot)

# Save plot
ggsave(
  filename = "Final_Exit_Project/figures/shock_index_over_time.png",
  plot = shock_plot,
  width = 8,
  height = 5,
  dpi = 300
)

# Check figures
list.files("Final_Exit_Project/figures")

############################################################
# Step 21: Robustness Check 1
# Alternative shock index without inflation shock
############################################################

project_data <- project_data %>%
  mutate(
    shock_index_alt1 = (
      financial_crisis +
        covid_shock +
        gdp_contraction
    ) / 3
  )

analysis_data_alt1 <- project_data %>%
  filter(
    !is.na(shadow_proxy),
    !is.na(gdp_growth),
    !is.na(shock_index_alt1)
  ) %>%
  arrange(iso3c, year)

var_data_alt1 <- analysis_data_alt1 %>%
  group_by(year) %>%
  summarise(
    shadow_proxy = mean(shadow_proxy, na.rm = TRUE),
    gdp_growth = mean(gdp_growth, na.rm = TRUE),
    shock_index_alt1 = mean(shock_index_alt1, na.rm = TRUE)
  ) %>%
  ungroup() %>%
  arrange(year)

# Prepare VAR data
var_model_data_alt1 <- var_data_alt1 %>%
  dplyr::select(shadow_proxy, gdp_growth, shock_index_alt1)

# Lag selection for robustness model
lag_selection_alt1 <- VARselect(
  var_model_data_alt1,
  lag.max = 3,
  type = "const"
)

lag_selection_alt1

# Estimate robustness VAR using 1 lag for comparability
var_model_alt1 <- VAR(
  var_model_data_alt1,
  p = 1,
  type = "const"
)

summary(var_model_alt1)

# IRF for alternative shock index
irf_alt1 <- irf(
  var_model_alt1,
  impulse = "shock_index_alt1",
  response = c("shadow_proxy", "gdp_growth"),
  n.ahead = 10,
  boot = TRUE,
  ci = 0.95,
  runs = 1000
)

plot(irf_alt1)

# Save robustness IRF plot
png("Final_Exit_Project/figures/irf_robustness_alt_shock_index.png", width = 900, height = 800)
plot(irf_alt1)
dev.off()

# Save robustness outputs
capture.output(
  summary(var_model_alt1),
  file = "Final_Exit_Project/tables/var_model_robustness_alt_shock.txt"
)

write_csv(
  var_data_alt1,
  "Final_Exit_Project/data/pooled_yearly_var_data_alt_shock.csv"
)

# Check files
list.files("Final_Exit_Project/figures")
list.files("Final_Exit_Project/tables")
############################################################
# Step 22: Robustness Check 2
# Alternative MTA measurement model with trade openness
############################################################

# Use only rows where required variables are available
measurement_data_alt2 <- project_data %>%
  filter(
    !is.na(electricity_growth),
    !is.na(inflation),
    !is.na(industry_share),
    !is.na(trade_open)
  )

# Estimate alternative MTA-style model
mta_model_alt2 <- lm(
  electricity_growth ~ inflation + industry_share + trade_open + factor(iso3c),
  data = measurement_data_alt2
)

# View model results
summary(mta_model_alt2)

# Save residuals as alternative shadow proxy
measurement_data_alt2$shadow_proxy_alt2 <- residuals(mta_model_alt2)

############################################################
# Fix: remove any old duplicate alt2 columns before merging
############################################################

project_data <- project_data %>%
  dplyr::select(
    -any_of(c(
      "shadow_proxy_alt2",
      "shadow_proxy_alt2.x",
      "shadow_proxy_alt2.y"
    ))
  ) %>%
  left_join(
    measurement_data_alt2 %>%
      dplyr::select(iso3c, year, shadow_proxy_alt2),
    by = c("iso3c", "year")
  )

# Check alternative shadow proxy
summary(project_data$shadow_proxy_alt2)

############################################################
# Create analysis data for robustness check 2
############################################################

analysis_data_alt2 <- project_data %>%
  filter(
    !is.na(shadow_proxy_alt2),
    !is.na(gdp_growth),
    !is.na(shock_index)
  ) %>%
  arrange(iso3c, year)

# Check size and missing values
dim(analysis_data_alt2)
colSums(is.na(analysis_data_alt2))

############################################################
# Create pooled yearly VAR dataset for robustness check 2
############################################################

var_data_alt2 <- analysis_data_alt2 %>%
  group_by(year) %>%
  summarise(
    shadow_proxy_alt2 = mean(shadow_proxy_alt2, na.rm = TRUE),
    gdp_growth = mean(gdp_growth, na.rm = TRUE),
    shock_index = mean(shock_index, na.rm = TRUE)
  ) %>%
  ungroup() %>%
  arrange(year)

# View yearly data
print(var_data_alt2)

############################################################
# Estimate VAR for robustness check 2
############################################################

var_model_data_alt2 <- var_data_alt2 %>%
  dplyr::select(shadow_proxy_alt2, gdp_growth, shock_index)

# Lag selection
lag_selection_alt2 <- VARselect(
  var_model_data_alt2,
  lag.max = 3,
  type = "const"
)

lag_selection_alt2

# Estimate VAR(1) for comparability with baseline
var_model_alt2 <- VAR(
  var_model_data_alt2,
  p = 1,
  type = "const"
)

summary(var_model_alt2)

# Check stability
roots(var_model_alt2)

############################################################
# IRF for robustness check 2
############################################################

irf_alt2 <- irf(
  var_model_alt2,
  impulse = "shock_index",
  response = c("shadow_proxy_alt2", "gdp_growth"),
  n.ahead = 10,
  boot = TRUE,
  ci = 0.95,
  runs = 1000
)

# Plot IRF
plot(irf_alt2)

############################################################
# Save robustness check 2 outputs
############################################################

# Save IRF plot
png("Final_Exit_Project/figures/irf_robustness_alt_measurement.png", width = 900, height = 800)
plot(irf_alt2)
dev.off()

# Save alternative MTA model output
capture.output(
  summary(mta_model_alt2),
  file = "Final_Exit_Project/tables/mta_measurement_model_robustness_trade.txt"
)

# Save alternative VAR model output
capture.output(
  summary(var_model_alt2),
  file = "Final_Exit_Project/tables/var_model_robustness_alt_measurement.txt"
)

# Save lag selection output
capture.output(
  lag_selection_alt2,
  file = "Final_Exit_Project/tables/var_lag_selection_robustness_alt_measurement.txt"
)

# Save stability roots
stability_table_alt2 <- data.frame(
  root_number = 1:length(roots(var_model_alt2)),
  root_value = roots(var_model_alt2),
  stable = roots(var_model_alt2) < 1
)

write_csv(
  stability_table_alt2,
  "Final_Exit_Project/tables/var_stability_roots_robustness_alt_measurement.csv"
)

# Save yearly VAR data
write_csv(
  var_data_alt2,
  "Final_Exit_Project/data/pooled_yearly_var_data_alt_measurement.csv"
)

# Check saved files
list.files("Final_Exit_Project/figures")
list.files("Final_Exit_Project/tables")
list.files("Final_Exit_Project/data")

############################################################
# Step 23: Create variable dictionary
############################################################

variable_dictionary <- data.frame(
  variable_name = c(
    "country",
    "iso3c",
    "year",
    "real_gdp",
    "gdp_growth",
    "industry_share",
    "inflation",
    "electricity_pc",
    "trade_open",
    "electricity_growth",
    "log_real_gdp",
    "shadow_proxy",
    "financial_crisis",
    "covid_shock",
    "inflation_shock",
    "gdp_contraction",
    "shock_index",
    "shock_index_alt1",
    "shadow_proxy_alt2"
  ),
  description = c(
    "Country name",
    "Three-letter country code",
    "Calendar year",
    "GDP in constant 2015 US dollars",
    "Annual GDP growth rate",
    "Industry including construction, value added as percent of GDP",
    "Consumer price inflation, annual percent",
    "Electric power consumption in kWh per capita",
    "Trade as percent of GDP",
    "Log difference growth rate of electric power consumption per capita",
    "Natural logarithm of real GDP",
    "Baseline MTA-style residual proxy for shadow economic activity",
    "Dummy equal to 1 for 2008 and 2009, 0 otherwise",
    "Dummy equal to 1 for 2020 and 2021, 0 otherwise",
    "Dummy equal to 1 when inflation exceeds country-specific 75th percentile",
    "Dummy equal to 1 when GDP growth is negative",
    "Baseline overlapping shock index using four shock components",
    "Alternative shock index excluding inflation shock",
    "Alternative MTA-style shadow proxy including trade openness in measurement model"
  ),
  source_or_construction = c(
    "WDI metadata",
    "WDI metadata",
    "WDI metadata",
    "World Development Indicators: NY.GDP.MKTP.KD",
    "World Development Indicators: NY.GDP.MKTP.KD.ZG",
    "World Development Indicators: NV.IND.TOTL.ZS",
    "World Development Indicators: FP.CPI.TOTL.ZG",
    "World Development Indicators: EG.USE.ELEC.KH.PC",
    "World Development Indicators: NE.TRD.GNFS.ZS",
    "Constructed as 100 times log difference of electricity_pc",
    "Constructed as log(real_gdp)",
    "Residual from electricity_growth on inflation, industry_share, and country fixed effects",
    "Constructed manually based on global financial crisis years",
    "Constructed manually based on COVID shock years",
    "Constructed using country-specific inflation threshold",
    "Constructed from gdp_growth",
    "Average of financial_crisis, covid_shock, inflation_shock, and gdp_contraction",
    "Average of financial_crisis, covid_shock, and gdp_contraction",
    "Residual from alternative measurement model including trade_open"
  )
)

# View dictionary
print(variable_dictionary)

# Save dictionary
write_csv(
  variable_dictionary,
  "Final_Exit_Project/tables/variable_dictionary.csv"
)

# Check tables folder
list.files("Final_Exit_Project/tables")

############################################################
# Step 24: Create README file
############################################################

readme_text <- c(
  "# Final Exit Project Replication Package",
  "",
  "## Project title",
  "Shadow Economic Activity and Macroeconomic Shocks in Developing Countries",
  "",
  "## Project description",
  "This project replicates the logic of Abdel-Latif, Ouattara, and Murphy (2017) by constructing a proxy for shadow economic activity using an MTA-style measurement step and estimating dynamic responses to an overlapping macroeconomic shock index using VAR methods.",
  "",
  "## Data source",
  "Data are collected from the World Development Indicators using the WDI package in R.",
  "",
  "## Sample",
  "The sample includes 10 developing countries observed annually from 2000 to 2023. The countries are India, Pakistan, Bangladesh, Sri Lanka, Nepal, Indonesia, Philippines, Vietnam, Egypt, and Morocco.",
  "",
  "## Main variables",
  "- real_gdp: GDP in constant 2015 US dollars",
  "- gdp_growth: Annual GDP growth rate",
  "- industry_share: Industry value added as percent of GDP",
  "- inflation: Consumer price inflation",
  "- electricity_pc: Electric power consumption per capita",
  "- trade_open: Trade as percent of GDP",
  "- shadow_proxy: Baseline MTA-style residual proxy for shadow economic activity",
  "- shock_index: Overlapping macroeconomic shock index",
  "",
  "## Methodology",
  "1. Pull country-year data from the World Development Indicators.",
  "2. Construct electricity growth from electric power consumption per capita.",
  "3. Estimate an MTA-style measurement model and save residuals as the shadow activity proxy.",
  "4. Construct an overlapping shock index using financial crisis, COVID, inflation shock, and GDP contraction indicators.",
  "5. Estimate a VAR(1) model using shadow activity, GDP growth, and the shock index.",
  "6. Generate impulse response functions with 95 percent bootstrap confidence intervals.",
  "7. Conduct two robustness checks: an alternative shock index and an alternative measurement model including trade openness.",
  "8.An additional standardized panel VAR extension is estimated using the full country-year panel to preserve country-level variation.",
  "## Folder structure",
  "- data/: Cleaned datasets used for analysis",
  "- figures/: IRF and shock index figures",
  "- tables/: Descriptive statistics, model outputs, lag selection, stability checks, and variable dictionary",
  "- code/: R code file for the full project",
  "",
  "## How to run",
  "Open the R script and run it from top to bottom. The script downloads data, constructs variables, estimates models, and saves all outputs into the Final_Exit_Project folder.",
  "",
  "## Required R packages",
  "WDI, dplyr, tidyr, ggplot2, plm, vars, readr, tseries, panelvar",
  
  "## Notes",
  "The baseline VAR uses one lag because AIC, HQ, SC, and FPE select lag 1. Stability checks show all roots are below one in modulus."
)

writeLines(readme_text, "Final_Exit_Project/README.md")

# Check project folder
list.files("Final_Exit_Project")

list.files("Final_Exit_Project/code")

list.files("Final_Exit_Project", recursive = TRUE)

############################################################
# Stationarity checks for VAR variables
############################################################

library(tseries)

adf_shadow <- adf.test(var_data$shadow_proxy)
adf_gdp <- adf.test(var_data$gdp_growth)
adf_shock <- adf.test(var_data$shock_index)

stationarity_table <- data.frame(
  variable = c("shadow_proxy", "gdp_growth", "shock_index"),
  transformation = c(
    "Residual from MTA-style measurement model",
    "Annual GDP growth rate",
    "Bounded overlapping shock index"
  ),
  adf_statistic = c(
    as.numeric(adf_shadow$statistic),
    as.numeric(adf_gdp$statistic),
    as.numeric(adf_shock$statistic)
  ),
  p_value = c(
    adf_shadow$p.value,
    adf_gdp$p.value,
    adf_shock$p.value
  )
)

print(stationarity_table)

write_csv(
  stationarity_table,
  "Final_Exit_Project/tables/stationarity_checks.csv"
)
list.files("Final_Exit_Project/tables")



############################################################
#  Step 25: Standardized Panel VAR using country-year panel
############################################################

library(dplyr)
library(readr)
library(panelvar)

# Prepare standardized panel VAR dataset
pvar_data_std <- analysis_data %>%
  dplyr::select(
    iso3c,
    year,
    shadow_proxy,
    gdp_growth,
    shock_index
  ) %>%
  arrange(iso3c, year) %>%
  mutate(
    country_id = as.numeric(factor(iso3c)),
    year = as.numeric(year),
    shadow_proxy_std = as.numeric(scale(shadow_proxy)),
    gdp_growth_std = as.numeric(scale(gdp_growth)),
    shock_index_std = as.numeric(scale(shock_index))
  ) %>%
  dplyr::select(
    country_id,
    year,
    shadow_proxy_std,
    gdp_growth_std,
    shock_index_std
  )

# Convert to regular data.frame
pvar_data_std <- as.data.frame(pvar_data_std)

# Check data
str(pvar_data_std)
dim(pvar_data_std)
colSums(is.na(pvar_data_std))

# Estimate standardized Panel VAR
pvar_model_std <- pvargmm(
  dependent_vars = c("shadow_proxy_std", "gdp_growth_std", "shock_index_std"),
  lags = 1,
  transformation = "fod",
  data = pvar_data_std,
  panel_identifier = c("country_id", "year"),
  steps = c("twostep"),
  system_instruments = TRUE,
  max_instr_dependent_vars = 3,
  min_instr_dependent_vars = 2L,
  collapse = TRUE
)

# View standardized Panel VAR results
summary(pvar_model_std)

# Generate generalized impulse response functions
pvar_irf_std <- girf(
  pvar_model_std,
  n.ahead = 10,
  ma_approx_steps = 10
)

# Plot standardized Panel VAR IRFs
plot(pvar_irf_std)

# Save standardized Panel VAR IRF plot
png("Final_Exit_Project/figures/panel_var_irf_standardized.png", width = 1000, height = 800)
plot(pvar_irf_std)
dev.off()

# Save standardized Panel VAR model summary
capture.output(
  summary(pvar_model_std),
  file = "Final_Exit_Project/tables/panel_var_model_summary_standardized.txt"
)

# Save standardized panel VAR data
write_csv(
  pvar_data_std,
  "Final_Exit_Project/data/panel_var_data_standardized.csv"
)

# Check saved files
list.files("Final_Exit_Project/figures")
list.files("Final_Exit_Project/tables")
list.files("Final_Exit_Project/data")

############################################################
# Residual diagnostics for pooled VAR
############################################################

serial_diag <- serial.test(
  var_model,
  lags.pt = 5,
  type = "PT.asymptotic"
)

normality_diag <- normality.test(var_model)

arch_diag <- arch.test(
  var_model,
  lags.multi = 5
)

serial_diag
normality_diag
arch_diag
list.files("Final_Exit_Project/tables")
capture.output(
  serial_diag,
  file = "Final_Exit_Project/tables/pooled_var_serial_correlation_test.txt"
)

capture.output(
  normality_diag,
  file = "Final_Exit_Project/tables/pooled_var_normality_test.txt"
)

capture.output(
  arch_diag,
  file = "Final_Exit_Project/tables/pooled_var_arch_test.txt"
)

