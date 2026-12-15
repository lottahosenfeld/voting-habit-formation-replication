#install packages if not installed, and load them 
packages <- c("dplyr", "fixest", "tidycensus", "purrr")

missing_packages <- packages[!packages %in% installed.packages()[, "Package"]]

if (length(missing_packages) > 0) {
  install.packages(missing_packages, repos = "https://cloud.r-project.org")
}

library(dplyr)
library(fixest)
library(tidycensus)
library(purrr)


# Create turnout lag including 2004
turnout_lag_data <- turnout_history %>%
  transmute(fips, year = year + 4, turnout_lag = turnout)

# Merge all variables into one dataset

data_merge <- data_firststage %>%
  
  # long-term snowfall
  left_join(longterm_snow_5years, by = c("fips", "year"),
    relationship = "many-to-one") %>%
  
  # turnout lag
  left_join(turnout_lag_data, by = c("fips", "year"),
    relationship = "many-to-one") %>%
  
  # early voting
  left_join(early_counties, by = "fips",
    relationship = "many-to-one") %>%
  
  # income per capita
  left_join(income_counties,by = c("fips", "year"),
    relationship = "many-to-one") %>%
  
  #  population aged 65+
  left_join(age_counties, by = c("fips", "year"), 
            relationship = "many-to-one") %>%
  
  # Sort dataset
  arrange(fips, year)

data_merge <- data_merge %>%
  mutate(state_fips = substr(fips, 1, 2))

#common samplple
#required variables

required_vars_reduced <- c("turnout", "snowfall_mm", "turnout_lag",
  "longterm_snow_mean", "longterm_snow_sd", "log_income_pc",
  "share_65plus", "avg_early_share")

data_common_reduced <- data_merge %>%
  filter(!is.na(fips), !is.na(year), !is.na(state_fips),
    if_all(all_of(required_vars_reduced),
      ~ is.finite(.x)), between(turnout_lag, 0, 100))

# Number of observations in common sample
nrow(data_common_reduced)

#regression
# (1) Baseline

m1_reduced <- feols(turnout ~ snowfall_mm + turnout_lag +
    longterm_snow_mean + longterm_snow_sd | fips + year,
  data = data_common_reduced,
  cluster = ~state_fips)

# (2) Age interaction

m2_reduced <- feols(turnout ~ snowfall_mm * share_65plus + turnout_lag +
    longterm_snow_mean + longterm_snow_sd |fips + year,
  data = data_common_reduced,
  cluster = ~state_fips)

# (3) Personal income interaction

m3_reduced <- feols(turnout ~ snowfall_mm * log_income_pc +
    turnout_lag + longterm_snow_mean + longterm_snow_sd | fips + year,
  data = data_common_reduced, cluster = ~state_fips)

# (4) Early voting interaction

m4_reduced <- feols(turnout ~ snowfall_mm * avg_early_share +
    turnout_lag + longterm_snow_mean + longterm_snow_sd | fips + year,
  data = data_common_reduced, cluster = ~state_fips)

# (5) Full model

m5_reduced <- feols(turnout ~ snowfall_mm * share_65plus +
    snowfall_mm * log_income_pc + snowfall_mm * avg_early_share +
    turnout_lag + longterm_snow_mean + longterm_snow_sd | fips + year,
  data = data_common_reduced, cluster = ~state_fips)

turnout_dict_reduced <- c(
  snowfall_mm = "Election-Day Snowfall (mm)",
  turnout_lag = "Lagged Turnout",
  longterm_snow_mean = "Long-Term Mean Snowfall",
  longterm_snow_sd = "Long-Term Snowfall SD",
  
  share_65plus = "Population Aged 65+ (%)",
  log_income_pc = "Log Personal Income per Capita",
  avg_early_share = "Early Voting (% of CVAP)",
  
  "snowfall_mm:share_65plus" = "Snowfall × Age 65+",
  "snowfall_mm:log_income_pc" = "Snowfall × Log Income",
  "snowfall_mm:avg_early_share" = "Snowfall × Early Voting",
  
  fips = "County FE",
  year = "Year FE",
  state_fips = "State")

first_stage_overview_reduced <- etable(m1_reduced, m2_reduced, m3_reduced,
  m4_reduced, m5_reduced,
  
  headers = c(
    "(1) Baseline", "(2) Age", "(3) Income",
    "(4) Early Voting", "(5) Full"),
  
  dict = turnout_dict_reduced,
  digits = 3,
  fitstat = ~ n + r2 + wr2,
  
  signif.code = c("***" = 0.01, "**" = 0.05, "*" = 0.10 ),
  
  tex = FALSE)

View(as.data.frame(first_stage_overview_reduced))


#regression table

table_reduced <- as.data.frame(first_stage_overview_reduced)

# Assign column names

names(table_reduced) <- c("Variable", "(1) Baseline", "(2) Age",
  "(3) Income", "(4) Early Voting", "(5) Full")

# Remove redundant header rows

table_reduced <- table_reduced %>%
  filter(trimws(Variable) != "Dependent Var.",
    !grepl("Baseline", as.character(`(1) Baseline`),
      fixed = TRUE))

View(table_reduced)

