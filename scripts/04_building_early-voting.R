#install packages if not installed, and load them 
packages <- c("readxl", "dplyr", "stringr", "readr", "here")

missing_packages <- packages[!packages %in% installed.packages()[, "Package"]]

if (length(missing_packages) > 0) {
  install.packages(missing_packages, repos = "https://cloud.r-project.org")
}

library(readxl)
library(dplyr)
library(stringr)
library(readr)
library(here)



download.file(url = "https://www.eac.gov/sites/default/files/2026-09/EAVS_Time_Series_County_Collapse_2004_2024_Appended_Labels.xlsx",
              destfile = here("data", "election_data", "EAVS_Time_Series_County_Collapse_2004_2024_Appended_Labels.xlsx"),
              mode = "wb")

eavs <- read_excel(here(
  "data", "election_data",
  "EAVS_Time_Series_County_Collapse_2004_2024_Appended_Labels.xlsx"
))

eavs_early <- eavs %>%
  transmute(fips = str_pad(as.character(`FIPS County Code`), 5, pad = "0"),
    year = as.integer(Year),
    
    mail_voters = parse_number(
      as.character(`Voters Who Cast a Mail Ballot`)),
    
    early_voters = parse_number(
      as.character(
        `Voters Who Cast a Ballot During In-Person Early Voting`))
  ) %>%
  filter(year %in% c(2008, 2012, 2016, 2020, 2024))

#in the data frame, NAs are treated s -77, -88, -99 so we need to define them as NA
eavs_early <- eavs_early %>%
  mutate(mail_voters = if_else(mail_voters < 0, NA_real_, mail_voters),
    
    early_voters = if_else(early_voters < 0, NA_real_, early_voters))

#combine mail voting and in person voting
eavs_early <- eavs_early %>%
  mutate(
    early_total = mail_voters + early_voters
  )

range(eavs_early$mail_voters, na.rm = TRUE)
range(eavs_early$early_voters, na.rm = TRUE)
range(eavs_early$early_total, na.rm = TRUE)

#als prozent mit cvap
cvap_early <- data_firststage %>%
  transmute(
    fips = str_pad(as.character(fips), 5, pad = "0"),
    year = as.integer(year),
    cvap = cvap
  ) %>%
  distinct()

eavs_early_cvap <- eavs_early %>%
  left_join(cvap_early, by = c("fips", "year"), relationship = "many-to-one")

eavs_early_cvap <- eavs_early_cvap %>%
  mutate(early_share_cvap = if_else(cvap > 0,
      early_total / cvap * 100, NA_real_))

early_counties <- eavs_early_cvap %>%
  group_by(fips) %>%
  summarise(
    avg_early_share = if (all(is.na(early_share_cvap))) {
      NA_real_
    } else {
      mean(early_share_cvap, na.rm = TRUE)
    },
    
    n_early_years = n_distinct(year[!is.na(early_share_cvap)]),
    
    .groups = "drop"
  )

head(early_counties)
dim(early_counties)
summary(early_counties$avg_early_share)
range(early_counties$avg_early_share, na.rm = TRUE)

early_counties %>%
  count(n_early_years)

#jährlich statt durchschnitt 
# Construct election-specific early voting rates

early_counties_yearly <- eavs_early_cvap %>%
  select(
    fips,
    year,
    early_share_cvap
  ) %>%
  arrange(fips, year)

# check data availability by election year

early_counties_yearly %>%
  group_by(year) %>%
  summarise(
    n_counties = n_distinct(fips),
    n_valid = sum(!is.na(early_share_cvap)),
    n_missing = sum(is.na(early_share_cvap)),
    mean_early = mean(early_share_cvap, na.rm = TRUE),
    median_early = median(early_share_cvap, na.rm = TRUE),
    .groups = "drop"
  )

# exclude values that are not between 0 and 100  
eavs_early_cvap <- eavs_early_cvap %>%
  mutate(early_share_cvap = if_else(
    between(early_share_cvap, 0, 100),
    early_share_cvap,
    NA_real_))

early_counties <- eavs_early_cvap %>%
  group_by(fips) %>%
  summarise(
    avg_early_share = if (all(is.na(early_share_cvap))) {NA_real_} else {
      mean(early_share_cvap, na.rm = TRUE)},
    n_early_years = n_distinct(
      year[!is.na(early_share_cvap)]),
    .groups = "drop")
