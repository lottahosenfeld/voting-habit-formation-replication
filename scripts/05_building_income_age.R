#install packages if not installed, and load them 
packages <- c("dplyr", "tidyr", "readr", "tidycensus", "purrr", "here")

missing_packages <- packages[!packages %in% installed.packages()[, "Package"]]

if (length(missing_packages) > 0) {
  install.packages(missing_packages, repos = "https://cloud.r-project.org")}

library(dplyr)
library(tidyr)
library(readr)
library(tidycensus)
library(purrr)
library(here)

# Personal income

download.file(
  url = "https://apps.bea.gov/regional/zip/CAINC1.zip",
  destfile = here("data", "personal_income.zip"),
  mode = "wb")

unzip(here("data", "personal_income.zip"),
  exdir = here("data", "personal_income"))

personal_income <- read_csv(
  here("data", "personal_income",
       "CAINC1__ALL_AREAS_1969_2025.csv"),
  col_types = cols(GeoFIPS = col_character()))

personal_income_pc <- personal_income %>%
  filter(LineCode == 3)

income_counties <- personal_income_pc %>%
  mutate(fips = trimws(GeoFIPS)) %>%
  filter(
    grepl("^[0-9]{5}$", fips),
    substr(fips, 3, 5) != "000"
  ) %>%
  select(fips, `2008`, `2012`, `2016`, `2020`, `2024`) %>%
  pivot_longer(
    cols = -fips,
    names_to = "year",
    values_to = "income_pc") %>%
  mutate(year = as.integer(year),
    income_pc = parse_number(
      income_pc,
      na = c("", "NA", "(NA)", "(D)", "(L)")
    ),
    log_income_pc = log(
      if_else(income_pc > 0, income_pc, NA_real_)))

#over 65 share 
# Share of population aged 65 and older

# Share of population aged 65 and older

# Load the processed ACS data provided in the replication package.
# The data were originally retrieved from the ACS 5-year estimates
# using table B01001 (Sex by Age), but I uploaded them because you would need 
#API key otherwise
# On the bottom of this script you can see how I did it originally

#press cmd shift c to get rid of the ##

# age_counties <- read_csv(
#   here("data", "age_data", "age_counties.csv"),
#   col_types = cols(
#     fips = col_character(),
#     year = col_integer(),
#     share_65plus = col_double()
#   )
# )
# 
# #original construction of share 65+ 
# # Election years and corresponding ACS years
# election_years <- c(2008, 2012, 2016, 2020, 2024)
# acs_years <- c(2009, 2012, 2016, 2020, 2024)
# 
# # ACS variables for population aged 65 and older
# age_old_vars <- paste0(
#   "B01001_",
#   sprintf("%03d", c(20:25, 44:49))
# )
# 
# # Download ACS data and calculate population share aged 65+
# age_counties <- map2_dfr(
#   election_years,
#   acs_years,
#   function(election_year, acs_year) {
#     
#     get_acs(
#       geography = "county",
#       variables = c("B01001_001", age_old_vars),
#       year = acs_year,
#       survey = "acs5",
#       output = "wide"
#     ) %>%
#       mutate(
#         population_total = B01001_001E,
#         population_65plus = rowSums(
#           pick(all_of(paste0(age_old_vars, "E"))),
#           na.rm = FALSE
#         ),
#         share_65plus = if_else(
#           population_total > 0,
#           population_65plus / population_total * 100,
#           NA_real_)) %>%
#       transmute(fips = GEOID, year = election_year, share_65plus)})

