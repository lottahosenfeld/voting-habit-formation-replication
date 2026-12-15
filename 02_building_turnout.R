# install packages if not installed, and load them 
packages <- c("here", "dplyr")

missing_packages <- packages[!packages %in% installed.packages()[, "Package"]]

if (length(missing_packages) > 0) {
  install.packages(missing_packages, repos = "https://cloud.r-project.org")
}

library(here)
library(dplyr)

# Create data directory

dir.create(
  here("data", "population_data"),
  recursive = TRUE,
  showWarnings = FALSE
)

#download cvap 

download.file(url = "https://www2.census.gov/programs-surveys/decennial/rdo/datasets/2009/2009-cvap/CVAP_2005-2009_ACS_csv_files.zip",
              destfile = here("data", "population_data", "CVAP_2005-2009.zip"),
              mode = "wb")

unzip(here("data", "population_data", "CVAP_2005-2009.zip"),
  exdir = here("data", "population_data"))

#"CVAP Files" 

download.file(url = "https://www2.census.gov/programs-surveys/decennial/rdo/datasets/2012/2012-cvap/CVAP_2008-2012_ACS_csv_files.zip",
              destfile = here("data", "population_data", "CVAP_2008-2012.zip"),
              mode = "wb")

unzip(here("data", "population_data", "CVAP_2008-2012.zip"),
  exdir = here("data", "population_data", "CVAP_2008-2012"))

#"CVAP_2008-2012"

download.file(url = "https://www2.census.gov/programs-surveys/decennial/rdo/datasets/2016/2016-cvap/CVAP_2012-2016_ACS_csv_files.zip",
              destfile = here("data", "population_data", "CVAP_2012-2016.zip"),
              mode = "wb")

unzip(here("data", "population_data", "CVAP_2012-2016.zip"),
  exdir = here("data", "population_data", "CVAP_2012-2016"))

# "CVAP_2012-2016"

download.file(url = "https://www2.census.gov/programs-surveys/decennial/rdo/datasets/2020/2020-cvap/CVAP_2016-2020_ACS_csv_files.zip",
              destfile = here("data", "population_data", "CVAP_2016-2020.zip"),
              mode = "wb")

unzip(here("data", "population_data", "CVAP_2016-2020.zip"),
  exdir = here("data", "population_data", "CVAP_2016-2020"))

#heißt "CVAP_2016-2020"

download.file(url = "https://www2.census.gov/programs-surveys/decennial/rdo/datasets/2024/2024-cvap/CVAP_2020-2024_ACS_csv_files.zip",
              destfile = here("data", "population_data", "CVAP_2020-2024.zip"),
              mode = "wb")

unzip(
  here("data", "population_data", "CVAP_2020-2024.zip"),
  exdir = here("data", "population_data", "CVAP_2020-2024")
)

#heißt "CVAP_2020-2024"

# for 2008
population_2005_2009 <- read.csv(here("data", "population_data", "CVAP Files", "County.csv"))

population_2008 <- population_2005_2009 %>%
  filter(LNTITLE == "Total") %>%
  transmute(fips = substr(GEOID, nchar(GEOID) - 4, nchar(GEOID)),
    year = 2008, cvap = CVAP_EST)

population_2008 %>%
  count(fips) %>%
  filter(n > 1)

#mergen 2008 voters and CVAP
data_2008 <- data_2008 %>%
  left_join(population_2008, by = c("fips", "year"))
         
data_2008 <- data_2008 %>%
  mutate( turnout = total_votes / cvap * 100 )

# same thing for 2012
population_2008_2012 <- read.csv(here("data", "population_data", "CVAP_2008-2012", "County.csv"))

population_2012 <- population_2008_2012 %>%
  filter(LNTITLE == "Total") %>%
  transmute(fips = substr(GEOID, nchar(GEOID) - 4, nchar(GEOID)),
  year = 2012, cvap = CVAP_EST)

population_2012 %>%
  count(fips) %>%
  filter(n > 1)

data_2012 <- data_2012 %>%
  left_join(population_2012,
    by = c("fips", "year"))

data_2012 <- data_2012 %>%
  mutate( turnout = total_votes / cvap * 100 )

#same thing for 2016
population_2012_2016 <- read.csv(here("data", "population_data", "CVAP_2012-2016", "County.csv"))

population_2016 <- population_2012_2016 %>%
  filter(LNTITLE == "Total") %>%
  transmute(fips = substr(GEOID, nchar(GEOID) - 4, nchar(GEOID)), year = 2016,
    cvap = CVAP_EST)

data_2016 <- data_2016 %>%
  left_join(population_2016, by = c("fips", "year"))

data_2016 <- data_2016 %>%
  mutate(turnout = total_votes / cvap * 100)

# same thing for 2020
population_2016_2020 <- read.csv(here("data", "population_data", "CVAP_2016-2020", "County.csv"))

population_2020 <- population_2016_2020 %>%
  filter(lntitle == "Total") %>%
  transmute(fips = substr(geoid, nchar(geoid) - 4, nchar(geoid)),
    year = 2020, cvap = cvap_est)

data_2020 <- data_2020 %>%
  left_join(population_2020, by = c("fips", "year"))

data_2020 <- data_2020 %>%
  mutate(turnout = total_votes / cvap * 100)

#same thing for 2024
population_2020_2024 <- read.csv(here("data", "population_data", "CVAP_2020-2024", "County.csv"))

population_2024 <- population_2020_2024 %>%
  filter(lntitle == "Total") %>%
  transmute(fips = substr(geoid, nchar(geoid) - 4, nchar(geoid)),
    year = 2024, cvap = cvap_est)

data_2024 <- data_2024 %>%
  left_join(population_2024, by = c("fips", "year"))

data_2024 <- data_2024 %>%
  mutate(turnout = total_votes / cvap * 100)

#combine all
data_all <- bind_rows(
  data_2008, data_2012,data_2016, data_2020, data_2024)

data_overview <- data_all %>%
  group_by(year) %>%
  summarise(
    `N Counties` = n(),
    `Total Votes` = sum(total_votes, na.rm = TRUE),
    `Total CVAP` = sum(cvap, na.rm = TRUE),
    `Aggregate Turnout (%)` =
      sum(total_votes, na.rm = TRUE) /
      sum(cvap, na.rm = TRUE) * 100,
    `Mean Snowfall (mm)` = mean(snowfall_mm, na.rm = TRUE),
    `Max Snowfall (mm)` = max(snowfall_mm, na.rm = TRUE),
    `Counties with Snow` = sum(snowfall_mm > 0, na.rm = TRUE),
    `Counties with Snow (%)` =
      mean(snowfall_mm > 0, na.rm = TRUE) * 100,
    `Missing CVAP` = sum(is.na(cvap)),
    `Missing Snowfall` = sum(is.na(snowfall_mm))) %>%
  mutate(
    `Aggregate Turnout (%)` = round(`Aggregate Turnout (%)`, 1),
    `Mean Snowfall (mm)` = round(`Mean Snowfall (mm)`, 2),
    `Max Snowfall (mm)` = round(`Max Snowfall (mm)`, 1),
    `Counties with Snow (%)` = round(`Counties with Snow (%)`, 1))

data_overview