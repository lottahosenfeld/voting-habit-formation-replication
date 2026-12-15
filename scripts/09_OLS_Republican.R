# Install required package if not already installed
#install packages if not installed, and load them 
packages <- c("fixest")

missing_packages <- packages[!packages %in% installed.packages()[, "Package"]]

if (length(missing_packages) > 0) {
  install.packages(missing_packages, repos = "https://cloud.r-project.org")
}

library(fixest)

# (1) Baseline

m1_rep <- feols(
  rep_vote_share ~ snowfall_mm +
    rep_vote_share_lag +
    longterm_snow_mean +
    longterm_snow_sd |
    fips + year,
  data = data_party_common_reduced,
  cluster = ~state_fips
)

# (2) Age interaction

m2_rep <- feols(
  rep_vote_share ~ snowfall_mm * share_65plus +
    rep_vote_share_lag +
    longterm_snow_mean +
    longterm_snow_sd |
    fips + year,
  data = data_party_common_reduced,
  cluster = ~state_fips
)

# (3) Personal income interaction

m3_rep <- feols(
  rep_vote_share ~ snowfall_mm * log_income_pc +
    rep_vote_share_lag +
    longterm_snow_mean +
    longterm_snow_sd |
    fips + year,
  data = data_party_common_reduced,
  cluster = ~state_fips
)

# (4) Early voting interaction

m4_rep <- feols(
  rep_vote_share ~ snowfall_mm * avg_early_share +
    rep_vote_share_lag +
    longterm_snow_mean +
    longterm_snow_sd |
    fips + year,
  data = data_party_common_reduced,
  cluster = ~state_fips
)


# (5) Full model

m5_rep <- feols(
  rep_vote_share ~ snowfall_mm * share_65plus +
    snowfall_mm * log_income_pc +
    snowfall_mm * avg_early_share +
    rep_vote_share_lag +
    longterm_snow_mean +
    longterm_snow_sd |
    fips + year,
  data = data_party_common_reduced,
  cluster = ~state_fips
)

# Store Republican models

rep_models_reduced <- list(
  Baseline = m1_rep,
  Age = m2_rep,
  Income = m3_rep,
  "Early Voting" = m4_rep,
  Full = m5_rep
)

# Check estimation sample sizes

sapply(rep_models_reduced, nobs)

stopifnot(
  length(unique(sapply(rep_models_reduced, nobs))) == 1
)

rep_dict_reduced <- c(
  rep_vote_share = "Republican Vote Share",
  rep_vote_share_lag = "Lagged Republican Vote Share",
  
  snowfall_mm = "Election-Day Snowfall (mm)",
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
  state_fips = "State"
)

first_stage_rep <- etable(
  m1_rep,
  m2_rep,
  m3_rep,
  m4_rep,
  m5_rep,
  
  dict = rep_dict_reduced,
  depvar = FALSE,
  digits = 3,
  fitstat = ~ n + r2 + wr2,
  
  signif.code = c(
    "***" = 0.01,
    "**" = 0.05,
    "*" = 0.10
  ),
  
  tex = FALSE
)

View(as.data.frame(first_stage_rep))

