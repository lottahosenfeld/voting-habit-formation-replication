# turnout second stage
#install packages if not installed, and load them 
packages <- c("dplyr", "fixest")

missing_packages <- packages[!packages %in% installed.packages()[, "Package"]]

if (length(missing_packages) > 0) {
  install.packages(missing_packages, repos = "https://cloud.r-project.org")
}

library(dplyr)
library(fixest)

# Calculate county-level characteristics
county_characteristics <- data_common_reduced %>%
  group_by(fips) %>%
  summarise(
    avg_age_65plus = mean(share_65plus, na.rm = TRUE),
    avg_log_income_pc = mean(log_income_pc, na.rm = TRUE),
    avg_early_share = mean(avg_early_share, na.rm = TRUE),
    .groups = "drop")

# Calculate medians for split sample 
median_age <- median(
  county_characteristics$avg_age_65plus,
  na.rm = TRUE)

median_income <- median(
  county_characteristics$avg_log_income_pc,
  na.rm = TRUE)

median_early <- median(county_characteristics$avg_early_share,
  na.rm = TRUE)

median_age
median_income
median_early

# Create median split indicators
county_splits <- county_characteristics %>%
  mutate(age_group = if_else(
      avg_age_65plus > median_age,
      "High Age",
      "Low Age"),
    income_group = if_else(
      avg_log_income_pc > median_income,
      "High Income",
      "Low Income"),
    early_group = if_else(
      avg_early_share > median_early,
      "High Early Voting",
      "Low Early Voting")) %>%
  select(fips, age_group, income_group, early_group)

# merge
data_splits <- data_common_reduced %>%
  left_join(county_splits,
    by = "fips", relationship = "many-to-one")

# Check age groups
data_splits %>%
  group_by(age_group) %>%
  summarise(observations = n(),
    counties = n_distinct(fips),
    .groups = "drop")

# Check income groups

data_splits %>%
  group_by(income_group) %>%
  summarise(observations = n(),
    counties = n_distinct(fips),
    .groups = "drop")

# Check early voting groups
data_splits %>%
  group_by(early_group) %>%
  summarise(observations = n(),
    counties = n_distinct(fips),
    .groups = "drop")

#standardize fips
standardize_keys <- function(data) {
  data %>%
    mutate(
      fips = stringr::str_pad(as.character(fips), 5, pad = "0"),
      year = as.integer(year))}

# Create snowfall lag
snowfall_previous <- data_firststage %>%
  standardize_keys() %>%
  transmute(fips,
    year = year + 4,
    snowfall_lag = snowfall_mm)

# Merge lagged snowfall into split sample dataset
data_iv_splits <- data_splits %>%
  standardize_keys() %>%
  select(-any_of("snowfall_lag")) %>%
  left_join(snowfall_previous,
    by = c("fips", "year"),
    relationship = "many-to-one") %>%
  filter(
    year %in% c(2012, 2016, 2020, 2024),
    is.finite(snowfall_lag))

data_iv_splits %>%
  group_by(year) %>%
  summarise(
    observations = n(),
    counties = n_distinct(fips),
    .groups = "drop")

# Define IV estimation samples
iv_samples <- list(
  "Full Sample" = data_iv_splits,
  
  "Low Age" = data_iv_splits %>%
    filter(age_group == "Low Age"),
  
  "High Age" = data_iv_splits %>%
    filter(age_group == "High Age"),
  
  "Low Income" = data_iv_splits %>%
    filter(income_group == "Low Income"),
  
  "High Income" = data_iv_splits %>%
    filter(income_group == "High Income"),
  
  "Low Early Voting" = data_iv_splits %>%
    filter(early_group == "Low Early Voting"),
  
  "High Early Voting" = data_iv_splits %>%
    filter(early_group == "High Early Voting")
)

# Check sample sizes

sapply(iv_samples, nrow)

sapply(iv_samples, function(x) n_distinct(x$fips))

sapply(iv_samples, function(x) n_distinct(x$state_fips))


# IV regression function

estimate_iv <- function(dataset) {
  
  feols(turnout ~ snowfall_mm + longterm_snow_mean +
      longterm_snow_sd | fips + year |
      turnout_lag ~ snowfall_lag,
    data = dataset,
    cluster = ~state_fips)}

# Estimate IV models separately for each sample
iv_models_splits <- lapply(iv_samples, estimate_iv)

# Define variable labels for IV regression tables

iv_dict_splits <- c(
  turnout = "Voter Turnout",
  turnout_lag = "Lagged Turnout (IV)",
  fit_turnout_lag = "Lagged Turnout (IV)",
  snowfall_lag = "Lagged Election-Day Snowfall (mm)",
  snowfall_mm = "Election-Day Snowfall (mm)",
  longterm_snow_mean = "Long-Term Mean Snowfall",
  longterm_snow_sd = "Long-Term Snowfall SD",
  fips = "County FE",
  year = "Year FE",
  state_fips = "State"
)

second_stage_overview <- etable(iv_models_splits[[1]], 
  iv_models_splits[[2]], iv_models_splits[[3]], iv_models_splits[[4]], 
  iv_models_splits[[5]], iv_models_splits[[6]], iv_models_splits[[7]],
  
  stage = 2,
  
  headers = c("(1) Full Sample", "(2) Low Age", "(3) High Age",
    "(4) Low Income", "(5) High Income", "(6) Low Early Voting",
    "(7) High Early Voting"),
  
  dict = iv_dict_splits,
  digits = 3,
  fitstat = ~ n + ivf1 + ivwald1,
  
  signif.code = c("***" = 0.01, "**" = 0.05, "*" = 0.10),
  
  tex = FALSE)

View(as.data.frame(second_stage_overview))

second_stage_overview <- etable(iv_models_splits[[1]],
  iv_models_splits[[2]], iv_models_splits[[3]], iv_models_splits[[4]],
  iv_models_splits[[5]], iv_models_splits[[6]], iv_models_splits[[7]],
  
  stage = 2,
  
  headers = c("(1) Full Sample", "(2) Low Age", "(3) High Age",
    "(4) Low Income", "(5) High Income",
    "(6) Low Early Voting", "(7) High Early Voting"),
  
  dict = iv_dict_splits,
  digits = 3,
  fitstat = ~ n + ivf1 + ivwald1,
  
  signif.code = c("***" = 0.01, "**" = 0.05, "*" = 0.10),
  
  tex = FALSE
)

View(as.data.frame(second_stage_overview))

