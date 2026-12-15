install.packages(c("knitr", "kableExtra"))

library(dplyr)
library(tidyr)
library(knitr)
library(kableExtra)
library(here)

# Create directory for LaTeX tables
dir.create(here("tables"), showWarnings = FALSE)

#table 1: variable definitions and sources 

variable_definitions <- tibble::tribble(
  ~Variable, ~Definition, ~Unit, ~Source,
  
  "Voter Turnout",
  "Total presidential votes divided by CVAP",
  "%",
  "McGovern; U.S. Census Bureau",
  
  "Republican Vote Share",
  "Republican presidential votes divided by CVAP",
  "%",
  "McGovern; U.S. Census Bureau",
  
  "Democratic Vote Share",
  "Democratic presidential votes divided by CVAP",
  "%",
  "McGovern; U.S. Census Bureau",
  
  "Lagged Voter Turnout",
  "Voter turnout in the previous presidential election",
  "%",
  "McGovern; MIT Election Data; U.S. Census Bureau",
  
  "Lagged Republican Vote Share",
  "Republican vote share in the previous presidential election",
  "%",
  "McGovern; MIT Election Data; U.S. Census Bureau",
  
  "Lagged Democratic Vote Share",
  "Democratic vote share in the previous presidential election",
  "%",
  "McGovern; MIT Election Data; U.S. Census Bureau",
  
  "Election-Day Snowfall",
  "County-level mean snowfall on election day",
  "mm",
  "NOAA, National Gridded Snowfall Analysis",
  
  "Lagged Election-Day Snowfall",
  "Election-day snowfall in the previous presidential election",
  "mm",
  "NOAA, National Gridded Snowfall Analysis",
  
  "Long-Term Mean Snowfall",
  "Mean daily snowfall across the five Novembers preceding the election",
  "mm",
  "NOAA, GHCN-Daily",
  
  "Long-Term Snowfall SD",
  "Standard deviation of daily snowfall across the five Novembers preceding the election",
  "mm",
  "NOAA, GHCN-Daily",
  
  "Population Aged 65+",
  "Population aged 65 and older divided by total population",
  "%",
  "ACS, Table B01001",
  
  "Log Personal Income per Capita",
  "Natural logarithm of county-level nominal personal income per capita in the respective election year",
  "Log USD",
  "BEA, Regional Economic Accounts (CAINC1)",
  
  "Average Early Voting",
  "Mean share of mail and in-person early voters relative to CVAP across available presidential elections, 2008--2024",
  "%",
  "EAVS; U.S. Census Bureau"
)

# Create LaTeX table

table_variable_definitions <- variable_definitions %>%
  kbl(
    format = "latex",
    booktabs = TRUE,
    caption = "Variable Definitions and Data Sources",
    label = "variable_definitions",
    align = c("l", "l", "c", "l"),
    escape = TRUE
  ) %>%
  kable_styling(
    latex_options = "hold_position",
    font_size = 9,
    full_width = FALSE
  ) %>%
  column_spec(1, width = "3.0cm", bold = TRUE) %>%
  column_spec(2, width = "5.5cm") %>%
  column_spec(3, width = "0.8cm") %>%
  column_spec(4, width = "3.5cm") 
 

# Export LaTeX table

writeLines(
  as.character(table_variable_definitions),
  here("tables", "variable_definitions.tex"))


#table: summary statistics 

summary_data <- data_party_common_reduced

# Variable names and labels

variable_labels <- c(
  turnout = "Voter Turnout (%)",
  rep_vote_share = "Republican Vote Share (%)",
  dem_vote_share = "Democratic Vote Share (%)",
  turnout_lag = "Lagged Voter Turnout (%)",
  rep_vote_share_lag = "Lagged Republican Vote Share (%)",
  dem_vote_share_lag = "Lagged Democratic Vote Share (%)",
  snowfall_mm = "Election-Day Snowfall (mm)",
  longterm_snow_mean = "Long-Term Mean Snowfall (mm)",
  longterm_snow_sd = "Long-Term Snowfall SD (mm)",
  share_65plus = "Population Aged 65+ (%)",
  log_income_pc = "Log Personal Income per Capita",
  avg_early_share = "Average Early Voting (%)"
)

# Check sample size and variables

nrow(summary_data)

setdiff(
  names(variable_labels),
  names(summary_data)
)


# Calculate summary statistics
summary_statistics <- bind_rows(
  lapply(names(variable_labels), function(v) {
    
    x <- summary_data[[v]]
    x <- x[is.finite(x)]
    
    tibble(
      Variable = unname(variable_labels[v]),
      N = length(x),
      Mean = mean(x),
      SD = sd(x),
      Min = min(x),
      Median = median(x),
      Max = max(x)
    )
  })
)

# Inspect summary statistics

View(summary_statistics)


# Format summary statistics

summary_statistics_formatted <- summary_statistics %>%
  mutate(
    N = format(N, big.mark = ",", trim = TRUE),
    across(
      c(Mean, SD, Min, Median, Max),
      ~ sprintf("%.2f", .x)
    )
  )

# Create LaTeX table

table_summary_statistics <- summary_statistics_formatted %>%
  kbl(
    format = "latex",
    booktabs = TRUE,
    caption = "Summary Statistics",
    label = "summary_statistics",
    align = c("l", rep("r", 6)),
    escape = TRUE
  ) %>%
  kable_styling(
    latex_options = "hold_position",
    font_size = 10,
    full_width = FALSE
  ) %>%
  pack_rows(
    "Panel A: Electoral Outcomes",
    1, 6,
    bold = TRUE,
    italic = FALSE
  ) %>%
  pack_rows(
    "Panel B: Weather Variables",
    7, 9,
    bold = TRUE,
    italic = FALSE
  ) %>%
  pack_rows(
    "Panel C: County Characteristics",
    10, 12,
    bold = TRUE,
    italic = FALSE
  ) 

# Export LaTeX table

writeLines(
  as.character(table_summary_statistics),
  here("tables", "summary_statistics.tex")
)
