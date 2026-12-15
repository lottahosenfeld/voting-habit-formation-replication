#install.packages if not installed, and load them 

packages <- c("R.utils", "data.table", "dplyr", "purrr", "sf", "stringr", "lubridate")

missing_packages <- packages[!packages %in% installed.packages()[, "Package"]]

if (length(missing_packages) > 0) {
  install.packages(missing_packages, repos = "https://cloud.r-project.org")
}

library(stringr)
library(R.utils)
library(data.table)
library(dplyr)
library(purrr)
library(sf)
library(lubridate)


#Building longterm snow 

#download data 
options(timeout = 1200)

dir.create("data/ghcn", recursive = TRUE, showWarnings = FALSE)

get_november_snow <- function(year) {
  
  message("Processing year: ", year)
  
  url <- paste0("https://www.ncei.noaa.gov/pub/data/ghcn/daily/by_year/",
    year,".csv.gz")
  
  file <- paste0("data/ghcn/", year, ".csv.gz")
  
  
  # download if it doesn't exist yet 
  if (!file.exists(file)) {message("Downloading ", year, "...")
    download.file(url, destfile = file, mode = "wb", method = "libcurl")}
  
  message("Reading ", year, "...")
  
  dat <- fread(file, header = FALSE, select = 1:4, col.names = c("station_id", "date",
      "element", "value"))
  
  dat %>%
    filter(substr(station_id, 1, 2) == "US", element == "SNOW",
      substr(as.character(date), 5, 6) == "11") %>%
    mutate(year = year) %>%
    select(station_id, year, date, value)}

#every year between 2000 and 2004 
years <- 2000:2024

november_snow <- map_dfr(years,get_november_snow)

november_snow <- november_snow %>%
  mutate(value = if_else(
      value < 0, NA_real_,
      as.numeric(value)))

#connect stations with counties 
stations_url <- paste0("https://www.ncei.noaa.gov/pub/data/ghcn/daily/",
  "ghcnd-stations.txt")

station_lines <- readLines(stations_url)

stations <- data.frame(
  station_id = trimws(substr(station_lines, 1, 11)),
  latitude   = as.numeric(substr(station_lines, 13, 20)),
  longitude  = as.numeric(substr(station_lines, 22, 30)),
  state      = trimws(substr(station_lines, 39, 40))
) %>%
  filter(substr(station_id, 1, 2) == "US",
    !is.na(latitude),
    !is.na(longitude))

#make geographical points out of it 
stations_sf <- st_as_sf(stations, 
coords = c("longitude", "latitude"), crs = 4326)

#same coordinate system 
stations_sf <- st_transform(stations_sf, st_crs(counties_contiguous))

#connect observations with counties 
stations_county <- st_join(
  stations_sf,
  counties_contiguous %>% select(GEOID),
  join = st_within) %>%
  filter(!is.na(GEOID)) %>%
  rename(fips = GEOID)

station_county_lookup <- stations_county %>%
  st_drop_geometry() %>%
  select(station_id, fips) %>%
  distinct()

head(station_county_lookup)

november_snow_county <- november_snow %>%
  inner_join(station_county_lookup,
    by = "station_id")

#snow history: mean of november snow in the past 5 years 
county_day_snow_rolling <- november_snow_county %>%
  mutate(date = as.Date(as.character(date), format = "%Y%m%d")) %>%
  filter(year >= 2003, year <= 2023,
    lubridate::month(date) == 11) %>%
  group_by(fips, date, year) %>%
  summarise(
    snowfall_daily_mm = mean(value, na.rm = TRUE),
    .groups = "drop")

wahljahre <- c(2008, 2012, 2016, 2020, 2024)

longterm_snow_5years <- dplyr::bind_rows(
  lapply(wahljahre, function(wahljahr) {
    
    county_day_snow_rolling %>%
      filter(
        year >= wahljahr - 5,
        year < wahljahr
      ) %>%
      group_by(fips) %>%
      summarise(
        longterm_snow_mean = mean(snowfall_daily_mm, na.rm = TRUE),
        longterm_snow_sd = sd(snowfall_daily_mm, na.rm = TRUE),
        n_weather_days = sum(!is.na(snowfall_daily_mm)),
        n_weather_years = n_distinct(year[!is.na(snowfall_daily_mm)]),
        .groups = "drop") %>%
      mutate(year = wahljahr)}))

#data first stage / OLS table
data_firststage <- data_all %>%
  filter(
    !is.na(turnout),
    !is.na(snowfall_mm),
    turnout <= 100)

nrow(data_all)
nrow(data_firststage)

#create turnout lag (without 2004 for 2008)
data_firststage_lag <- data_firststage %>%
  select(-any_of("turnout_lag")) %>%
  left_join(
    data_firststage %>%
      select(fips, year, turnout) %>%
      mutate(year = year + 4) %>%
      rename(turnout_lag = turnout),
    by = c("fips", "year"))

#2004 election data to have lag
#because the data needs to be requested from the official side, I uploaded it 
#in my repository 
#so if you downloaded it, this read.csv comman should work (I hope)
election_MIT <- read.csv((here("data", "election_data", "dataverse_files_MIT", "countypres_2000-2024.csv")))
                          
names(election_MIT)

election_MIT %>%
filter(year == 2004) %>%
head(10)
                          
#filter for 2004 
election_2004 <- election_MIT %>%
filter(year == 2004, mode == "TOTAL", !is.na(county_fips)) %>%
mutate(fips = sprintf("%05d", as.integer(county_fips))) %>%
group_by(fips, county_name, year) %>%
summarise(total_votes = first(totalvotes), .groups = "drop")
                          
#cvap 2004
download.file(url = "https://www2.census.gov/programs-surveys/decennial/rdo/datasets/2000/2000-cvap/stp_76.zip",
              destfile = here("data", "population_data", "CVAP_2000.zip"),
              mode = "wb")

unzip(here("data", "population_data", "CVAP_2000.zip"),
      exdir = here("data", "population_data"))


cvap_files_2000 <- list.files(
  here("data", "population_data", "Data Files"),
  pattern = "\\.txt$", full.names = TRUE,
  recursive = TRUE, ignore.case = TRUE)

zeilen <- unlist(lapply(cvap_files_2000, readLines))

# Read all CVAP 2000 text files
zeilen <- unlist(lapply(cvap_files_2000, readLines))                          

# Extract county-level citizen voting age population
cvap_2000 <- tibble(line = zeilen) %>%
  filter(str_detect(line, "^\\s*050\\s"),
    str_detect(line, "\\sCitizen\\s")) %>%
  transmute(fips = str_match(line, "^\\s*050\\s+(\\d{5})\\b")[, 2],
    cvap = as.numeric(str_extract(str_trim(line), "\\d+$")))

#now turnout 2004 with cvap from 2000
data_2004 <- election_2004 %>%
left_join(cvap_2000, by = "fips") %>%
mutate(turnout = total_votes / cvap * 100)
                          
#41 are missing 
data_2004 %>%
filter(is.na(cvap)) %>%
select(fips, county_name, total_votes) %>%
print(n = Inf)
                          
#throwout alaska, hawaii etc
data_2004_conus <- data_2004 %>%
filter(!substr(fips, 1, 2) %in%
c("02", "15", "60", "66", "69", "72", "78"),
!is.na(turnout),
is.finite(turnout))
                          
#include 
 turnout_history <- bind_rows(data_firststage %>%
select(fips, year, turnout),data_2004_conus %>%
select(fips, year, turnout))
                          
turnout_history %>%
count(year)
                          
                          
                          
                          
                          
                          
                          