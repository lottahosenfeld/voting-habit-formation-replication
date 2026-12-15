
#install packages if not installed, and load them 
packages <- c("here", "terra", "sf", "tigris", "terra", "dplyr", "tidyr", "readxl")

missing_packages <- packages[!packages %in% installed.packages()[, "Package"]]

if (length(missing_packages) > 0) {
  install.packages(missing_packages, repos = "https://cloud.r-project.org")
}

library(here)
library(terra)
library(sf)
library(tigris)
library(terra)
library(dplyr)
library(tidyr)
library(readxl)


# Create directories
dir.create(
  here("data", "election_data"),
  showWarnings = FALSE,
  recursive = TRUE
)

dir.create(here("data", "snowfall_data"),
           recursive = TRUE,
           showWarnings = FALSE)

# Download election data 2008–2016, 2020, 2024
download.file(url = "https://raw.githubusercontent.com/tonmcg/US_County_Level_Election_Results_08-24/refs/heads/master/US_County_Level_Presidential_Results_08-16.csv",
  destfile = here("data", "election_data",
                  "2008_2012_2016_US_County_Level_Presidential_Results.csv"),
  mode = "wb")

download.file(url = "https://raw.githubusercontent.com/tonmcg/US_County_Level_Election_Results_08-24/refs/heads/master/2020_US_County_Level_Presidential_Results.csv",
              destfile = here("data", "election_data",
                              "2020_US_County_Level_Presidential_Results.csv"),
              mode = "wb")

download.file(url = "https://raw.githubusercontent.com/tonmcg/US_County_Level_Election_Results_08-24/refs/heads/master/2024_US_County_Level_Presidential_Results.csv",
              destfile = here("data", "election_data",
                              "2024_US_County_Level_Presidential_Results.csv"),
              mode = "wb")

# Import election data 
election_2008_2012_2016 <- read.csv(here("data", "election_data", "2008_2012_2016_US_County_Level_Presidential_Results.csv"))
election_2020 <- read.csv(here("data", "election_data", "2020_US_County_Level_Presidential_Results.csv"))
election_2024 <- read.csv(here("data", "election_data", "2024_US_County_Level_Presidential_Results.csv"))

#from wide to long, add year, format fips, change county name to county
election_08_12_16_long <- election_2008_2012_2016 %>%
  select(fips_code, county, starts_with("total_")) %>%
  pivot_longer(cols = starts_with("total_"),names_to = "year", values_to = "total_votes") %>%
  mutate(year = as.integer(sub("total_", "", year)), fips = sprintf("%05d", fips_code)) %>%
  select(fips, county, year, total_votes)

election_20 <- election_2020 %>%
  transmute(fips = sprintf("%05d", county_fips), county = county_name, year = 2020,
            total_votes = total_votes)

election_24 <- election_2024 %>%
  transmute(fips = sprintf("%05d", county_fips),county = county_name,
            year = 2024, total_votes = total_votes)

#one big table
election_all <- bind_rows(election_08_12_16_long, election_20, election_24)

#download snowfall data 
download.file(url = "https://www.nohrsc.noaa.gov/snowfall_v2/data/200811/sfav2_CONUS_24h_2008110412.nc",
              destfile = here("data", "snowfall_data", "snowfall_4_nov_2008.nc"),
              mode = "wb")

download.file(url = "https://www.nohrsc.noaa.gov/snowfall_v2/data/201211/sfav2_CONUS_24h_2012110612.nc",
              destfile = here("data", "snowfall_data", "snowfall_6_nov_2012.nc"),
              mode = "wb")

download.file(url = "https://www.nohrsc.noaa.gov/snowfall_v2/data/201611/sfav2_CONUS_24h_2016110812.nc",
              destfile = here("data", "snowfall_data", "snowfall_8_nov_2016.nc"),
              mode = "wb")

download.file(url = "https://www.nohrsc.noaa.gov/snowfall_v2/data/202011/sfav2_CONUS_24h_2020110312.nc",
              destfile = here("data", "snowfall_data", "snowfall_3_nov_2020.nc"),
              mode = "wb")

download.file(url = "https://www.nohrsc.noaa.gov/snowfall_v2/data/202411/sfav2_CONUS_24h_2024110512.nc",
              destfile = here("data", "snowfall_data", "snowfall_5_nov_2024.nc"),
              mode = "wb")

#load snowfall data 
snow_4_nov_2008 <- rast(here("data", "snowfall_data", "snowfall_4_nov_2008.nc"))
snow_6_nov_2012 <- rast(here("data", "snowfall_data", "snowfall_6_nov_2012.nc"))
snow_8_nov_2016 <- rast(here("data", "snowfall_data", "snowfall_8_nov_2016.nc"))
snow_3_nov_2020 <- rast(here("data", "snowfall_data", "snowfall_3_nov_2020.nc"))
snow_5_nov_2024 <- rast(here("data", "snowfall_data", "snowfall_5_nov_2024.nc"))

#format snowfall data to county level
counties <- counties(cb = TRUE, year = 2024)
#filter counties outside of the territory (Alaska, Hawaii, American Samoa, Guam, Northern Mariana Islands, Puerto Rico, US Virgin Islands)
counties_contiguous <- counties %>%
  filter(!STATEFP %in% c( "02",  "15", "60", "66", "69", "72", "78" ))
#transform counties to terra objects
counties_vect <- vect(counties_contiguous)

#2008
#bring on same coordinate system
counties_vect_noaa <- project(counties_vect,crs(snow_4_nov_2008))

#now: overlay county with snowfall, put fips code on it, add year and mm
snow_county_2008 <- terra::extract(snow_4_nov_2008, counties_vect,fun = mean,
  na.rm = TRUE)

snow_county_2008$fips <- counties_contiguous$GEOID

snow_county_2008 <- snow_county_2008 %>%
  mutate(year = 2008,snowfall_mm = Data * 1000) %>%
  select(fips, year, snowfall_mm)

#combine with election data 
data_2008 <- election_all %>%
  filter(year == 2008) %>%
  left_join(snow_county_2008,
    by = c("fips", "year"))

data_2008 %>%
  filter(is.na(snowfall_mm)) %>%
  select(fips, county, year)    #check Nas

#same thing for 2012 (except for coordinate thing because thats already done)
snow_county_2012 <- terra::extract(snow_6_nov_2012,counties_vect_noaa,
  fun = mean,na.rm = TRUE)

snow_county_2012$fips <- counties_contiguous$GEOID

snow_county_2012 <- snow_county_2012 %>%
  mutate(year = 2012, snowfall_mm = Data * 1000) %>%
  select(fips, year, snowfall_mm)

data_2012 <- election_all %>%
  filter(year == 2012) %>%
  left_join(snow_county_2012,
    by = c("fips", "year"))

data_2012 %>%
  filter(is.na(snowfall_mm)) %>%
  select(fips, county, year)    

#same thing for 2016
snow_county_2016 <- terra::extract(snow_8_nov_2016, counties_vect_noaa,
  fun = mean,na.rm = TRUE)

snow_county_2016$fips <- counties_contiguous$GEOID

snow_county_2016 <- snow_county_2016 %>%
  mutate(year = 2016, snowfall_mm = Data * 1000) %>%
  select(fips, year, snowfall_mm)

data_2016 <- election_all %>%
  filter(year == 2016) %>%
  left_join(snow_county_2016, by = c("fips", "year"))

data_2016 %>%
  filter(is.na(snowfall_mm)) %>%
  select(fips, county, year)    

#same thing for 2020
snow_county_2020 <- terra::extract(snow_3_nov_2020, counties_vect_noaa,
fun = mean, na.rm = TRUE)

snow_county_2020$fips <- counties_contiguous$GEOID

snow_county_2020 <- snow_county_2020 %>%
  mutate(year = 2020, snowfall_mm = Data * 1000) %>%
  select(fips, year, snowfall_mm)

data_2020 <- election_all %>%
  filter(year == 2020) %>%
  left_join(snow_county_2020, by = c("fips", "year"))

data_2020 %>%
  filter(is.na(snowfall_mm)) %>%
  select(fips, county, year)  

#same thing for 2024  
snow_county_2024 <- terra::extract(snow_5_nov_2024, counties_vect_noaa,
  fun = mean,na.rm = TRUE)

snow_county_2024$fips <- counties_contiguous$GEOID

snow_county_2024 <- snow_county_2024 %>%
  mutate(
    year = 2024,
    snowfall_mm = Data * 1000
  ) %>%
  select(fips, year, snowfall_mm)

data_2024 <- election_all %>%
  filter(year == 2024) %>%
  left_join(
    snow_county_2024,
    by = c("fips", "year")
  )

#combine data
data_all <- bind_rows(data_2008, data_2012, data_2016, data_2020, data_2024)
