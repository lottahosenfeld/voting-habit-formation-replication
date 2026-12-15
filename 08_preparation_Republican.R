#prepare for republican analysis 
#install packages if not installed, and load them

packages <- c("dplyr", "tidyr", "stringr")

missing_packages <- packages[!packages %in% installed.packages()[, "Package"]]

if (length(missing_packages) > 0) {
  install.packages(missing_packages, repos = "https://cloud.r-project.org")
}

library(dplyr)
library(tidyr)
library(stringr)

# 2008–2016 rep data: convert wide to long format
party_2008_2016 <- election_2008_2012_2016 %>%
  select(fips_code,
         matches("^(dem|gop|total)_(2008|2012|2016)$")) %>%
  pivot_longer(
    cols = -fips_code,
    names_to = c(".value", "year"),
    names_sep = "_"
  ) %>%
  transmute(
    fips = str_pad(as.character(fips_code), 5, pad = "0"),
    year = as.integer(year),
    votes_dem = dem,
    votes_gop = gop,
    total_votes = total
  )

# 2020
party_2020 <- election_2020 %>%
  transmute(
    fips = str_pad(as.character(county_fips), 5, pad = "0"),
    year = 2020L,
    votes_dem,
    votes_gop,
    total_votes)

# 2024
party_2024 <- election_2024 %>%
  transmute(
    fips = str_pad(as.character(county_fips), 5, pad = "0"),
    year = 2024L,
    votes_dem,
    votes_gop,
    total_votes)

# Combine original election data
party_votes_original <- bind_rows(
  party_2008_2016,
  party_2020,
  party_2024) %>%
  arrange(fips, year)

# Extract Republican and Democratic votes for 2004
mit_party_2004 <- election_MIT %>%
  filter(year == 2004,
         office == "US PRESIDENT",
         mode == "TOTAL",
         party %in% c("REPUBLICAN", "DEMOCRAT"),
         !is.na(county_fips)) %>%
  transmute(fips = str_pad(as.character(county_fips), 5, pad = "0"),
            year,
            party,
            candidatevotes,
            total_votes = totalvotes)

mit_party_2004 %>%
  count(fips, year, party) %>%
  filter(n > 1)

# Convert 2004 party votes to wide format

party_2004 <- mit_party_2004 %>%
  pivot_wider(
    names_from = party,
    values_from = candidatevotes
  ) %>%
  rename(
    votes_dem = DEMOCRAT,
    votes_gop = REPUBLICAN
  ) %>%
  select(
    fips, year, votes_dem, votes_gop, total_votes)

head(party_2004)
dim(party_2004)

# Combine original election data with MIT data for 2004

party_votes_history <- bind_rows(
  party_2004,
  party_votes_original
) %>%
  arrange(fips, year)

party_votes_history %>%
  group_by(year) %>%
  summarise(
    observations = n(),
    counties = n_distinct(fips),
    missing_dem = sum(is.na(votes_dem)),
    missing_gop = sum(is.na(votes_gop)),
    missing_total = sum(is.na(total_votes)),
    .groups = "drop")

party_votes_history %>%
  count(fips, year) %>%
  filter(n > 1)

party_votes_history %>%
  filter(
    votes_dem < 0 |
      votes_gop < 0 |
      total_votes <= 0 |
      votes_dem + votes_gop > total_votes)

# Historical turnout data
turnout_votes_history <- bind_rows(
  data_2004_conus %>%
    select(fips, year, total_votes, cvap),
  
  data_firststage %>%
    select(fips, year, total_votes, cvap)) %>%
  standardize_keys()

# Compare total votes across datasets
party_votes_check <- turnout_votes_history %>%
  left_join(
    party_votes_history %>%
      rename(total_votes_party = total_votes),
    by = c("fips", "year"),
    relationship = "many-to-one") %>%
  mutate(difference = total_votes_party - total_votes)

party_votes_check %>%
  group_by(year) %>%
  summarise(observations = n(),
            missing_dem = sum(is.na(votes_dem)),
            missing_gop = sum(is.na(votes_gop)),
            missing_total = sum(is.na(total_votes_party)),
            different_total = sum(difference != 0, na.rm = TRUE),
            max_abs_difference = if (all(is.na(difference))) {
              NA_real_
            } else {
              max(abs(difference), na.rm = TRUE)
            },
            .groups = "drop"
  )

# Calculate party-specific vote shares
party_share_history <- party_votes_check %>%
  mutate(
    rep_vote_share = if_else(
      cvap > 0,
      votes_gop / cvap * 100,
      NA_real_),
    
    dem_vote_share = if_else(
      cvap > 0,
      votes_dem / cvap * 100,
      NA_real_
    )
  ) %>%
  select(
    fips, year, cvap,
    votes_gop, votes_dem,
    rep_vote_share, dem_vote_share
  ) %>%
  arrange(fips, year)

summary(party_share_history$rep_vote_share)
summary(party_share_history$dem_vote_share)

party_share_history %>%
  group_by(year) %>%
  summarise(
    observations = n(),
    missing_rep = sum(is.na(rep_vote_share)),
    missing_dem = sum(is.na(dem_vote_share)),
    mean_rep = mean(rep_vote_share, na.rm = TRUE),
    mean_dem = mean(dem_vote_share, na.rm = TRUE),
    .groups = "drop")

party_share_history %>%
  filter(
    rep_vote_share < 0 |
      dem_vote_share < 0 |
      rep_vote_share + dem_vote_share > 100)

# Create lagged party-specific vote shares
party_share_lags <- party_share_history %>%
  transmute(fips, year = year + 4,
            rep_vote_share_lag = rep_vote_share,
            dem_vote_share_lag = dem_vote_share)

# Combine party-specific outcomes with existing controls

data_party_merge <- data_merge %>%
  standardize_keys() %>%
  select(
    -any_of(c(
      "votes_gop",
      "votes_dem",
      "rep_vote_share",
      "dem_vote_share",
      "rep_vote_share_lag",
      "dem_vote_share_lag"
    ))
  ) %>%
  
  # Current party-specific vote shares
  
  left_join(
    party_share_history %>%
      select(
        fips, year,
        votes_gop, votes_dem,
        rep_vote_share, dem_vote_share
      ),
    by = c("fips", "year"),
    relationship = "many-to-one"
  ) %>%
  
  # Lagged party-specific vote shares
  
  left_join(
    party_share_lags,
    by = c("fips", "year"),
    relationship = "many-to-one"
  )

stopifnot(nrow(data_party_merge) == nrow(data_merge))

data_party_merge %>%
  group_by(year) %>%
  summarise(
    observations = n(),
    missing_rep = sum(is.na(rep_vote_share)),
    missing_dem = sum(is.na(dem_vote_share)),
    missing_rep_lag = sum(is.na(rep_vote_share_lag)),
    missing_dem_lag = sum(is.na(dem_vote_share_lag)),
    .groups = "drop")

# Required variables for common estimation sample

required_vars_party <- c(
  "turnout",
  "turnout_lag",
  "rep_vote_share",
  "rep_vote_share_lag",
  "dem_vote_share",
  "dem_vote_share_lag",
  "snowfall_mm",
  "longterm_snow_mean",
  "longterm_snow_sd",
  "share_65plus",
  "log_income_pc",
  "avg_early_share")

# Common estimation sample
data_party_common_reduced <- data_party_merge %>%
  filter(
    !is.na(fips),
    !is.na(year),
    !is.na(state_fips),
    if_all(
      all_of(required_vars_party),
      ~ is.finite(.x)))

# Exclude implausible lagged electoral outcomes

data_party_common_reduced <- data_party_common_reduced %>%
  filter(turnout_lag <= 100,
         rep_vote_share_lag <= 100,
         dem_vote_share_lag <= 100)


tibble(Sample = c(
  "Original Turnout Sample",
  "Common Party Sample"
),
Observations = c(
  nrow(data_common_reduced),
  nrow(data_party_common_reduced)
),
Counties = c(
  n_distinct(data_common_reduced$fips),
  n_distinct(data_party_common_reduced$fips)
)
)

data_party_common_reduced %>%
  count(year)