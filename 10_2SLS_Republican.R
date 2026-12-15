#first and second stage republican with split samples
#install packages if not installed, and load them 

packages <- c("fixest", "dplyr")

missing_packages <- packages[!packages %in% installed.packages()[, "Package"]]

if (length(missing_packages) > 0) {
  install.packages(missing_packages, repos = "https://cloud.r-project.org")
}

library(fixest)
library(dplyr)

# Assign existing county-level sample groups

# Merge county-level split indicators

data_rep_splits <- data_party_common_reduced %>%
  select(-any_of(c(
    "age_group",
    "early_group",
    "income_group"))) %>%
  left_join(
    county_splits,
    by = "fips",
    relationship = "many-to-one")


# Check missing group indicators

data_rep_splits %>%
  summarise(
    missing_age_group = sum(is.na(age_group)),
    missing_income_group = sum(is.na(income_group)),
    missing_early_group = sum(is.na(early_group)))


# Check group sizes
data_rep_splits %>% count(age_group)
data_rep_splits %>% count(income_group)
data_rep_splits %>% count(early_group)


# Add lagged election-day snowfall
data_rep_iv_splits <- data_rep_splits %>%
  standardize_keys() %>%
  select(-any_of("snowfall_lag")) %>%
  left_join(
    snowfall_previous,
    by = c("fips", "year"),
    relationship = "many-to-one"
  ) %>%
  filter(
    year %in% c(2012, 2016, 2020, 2024),
    is.finite(snowfall_lag))


# Check IV estimation sample

data_rep_iv_splits %>%
  group_by(year) %>%
  summarise(
    observations = n(),
    counties = n_distinct(fips),
    missing_rep = sum(is.na(rep_vote_share)),
    missing_rep_lag = sum(is.na(rep_vote_share_lag)),
    missing_snowfall_lag = sum(is.na(snowfall_lag)),
    .groups = "drop"
  )
# Define Republican IV estimation samples

# Define IV estimation samples

iv_samples_rep <- list(
  
  "Full Sample" = data_rep_iv_splits,
  
  "Low Age" = data_rep_iv_splits %>%
    filter(age_group == "Low Age"),
  
  "High Age" = data_rep_iv_splits %>%
    filter(age_group == "High Age"),
  
  "Low Income" = data_rep_iv_splits %>%
    filter(income_group == "Low Income"),
  
  "High Income" = data_rep_iv_splits %>%
    filter(income_group == "High Income"),
  
  "Low Early Voting" = data_rep_iv_splits %>%
    filter(early_group == "Low Early Voting"),
  
  "High Early Voting" = data_rep_iv_splits %>%
    filter(early_group == "High Early Voting")
)


# Check sample sizes
tibble(Sample = names(iv_samples_rep),
       
       Observations = sapply(
         iv_samples_rep,
         nrow),
       
       Counties = sapply(iv_samples_rep,
                         function(x) n_distinct(x$fips)),
       
       States = sapply(iv_samples_rep,
                       function(x) n_distinct(x$state_fips)))

# Verify completeness of split samples
stopifnot(
  nrow(iv_samples_rep[["Low Age"]]) +
    nrow(iv_samples_rep[["High Age"]]) ==
    nrow(iv_samples_rep[["Full Sample"]]),
  
  nrow(iv_samples_rep[["Low Income"]]) +
    nrow(iv_samples_rep[["High Income"]]) ==
    nrow(iv_samples_rep[["Full Sample"]]),
  
  nrow(iv_samples_rep[["Low Early Voting"]]) +
    nrow(iv_samples_rep[["High Early Voting"]]) ==
    nrow(iv_samples_rep[["Full Sample"]]))

# Republican 2SLS estimation function
estimate_iv_rep <- function(dataset) {
  
  feols(rep_vote_share ~ snowfall_mm +
          longterm_snow_mean +
          longterm_snow_sd |
          fips + year |
          rep_vote_share_lag ~ snowfall_lag,
        data = dataset,
        cluster = ~state_fips)}

# Estimate IV models separately for each sample
iv_models_rep_splits <- lapply(iv_samples_rep, estimate_iv_rep)

# First-stage coefficients of the instrument
lapply(iv_models_rep_splits,
       function(model) {
         coeftable(
           summary(model, stage = 1)
         )["snowfall_lag", , drop = FALSE]})

lapply(iv_models_rep_splits,
       function(model) {
         fitstat(
           model,
           ~ivwald1,
           cluster = ~state_fips)})

lapply(iv_models_rep_splits,
       function(model) {
         fitstat(model, ~ivf1)})

iv_dict_rep_splits <- c(
  rep_vote_share = "Republican Vote Share",
  
  fit_rep_vote_share_lag =
    "Lagged Republican Vote Share (IV)",
  
  rep_vote_share_lag =
    "Lagged Republican Vote Share (IV)",
  
  snowfall_mm = "Election-Day Snowfall (mm)",
  longterm_snow_mean = "Long-Term Mean Snowfall",
  longterm_snow_sd = "Long-Term Snowfall SD",
  
  fips = "County FE",
  year = "Year FE",
  state_fips = "State"
)

second_stage_rep_overview <- etable(
  iv_models_rep_splits[[1]],
  iv_models_rep_splits[[2]],
  iv_models_rep_splits[[3]],
  iv_models_rep_splits[[4]],
  iv_models_rep_splits[[5]],
  iv_models_rep_splits[[6]],
  iv_models_rep_splits[[7]],
  stage = 2,
  depvar = FALSE,
  dict = iv_dict_rep_splits,
  digits = 3,
  fitstat = ~n + ivf1 + ivwald1,
  signif.code = c("***" = 0.01, "**" = 0.05, "*" = 0.10),
  tex = FALSE)

View(as.data.frame(second_stage_rep_overview))


