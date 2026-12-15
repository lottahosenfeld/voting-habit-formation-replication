#results for latex
#install packages if not installed, and load them 
packages <- c("fixest", "ggplot2",
              "patchwork", "here", "scales")

missing_packages <- packages[!packages %in% installed.packages()[, "Package"]]

if (length(missing_packages) > 0) {
  install.packages(missing_packages, repos = "https://cloud.r-project.org")
}

library(fixest)
library(ggplot2)
library(patchwork)
library(here)

# Create output directory

dir.create(here("figures"), showWarnings = FALSE, recursive = TRUE)

# Create table OLS turnout 
  
etable(m1_reduced, m2_reduced, m3_reduced, m4_reduced, m5_reduced,
  headers = c("Baseline", "Age", "Income", "Early Voting", "Full"),
  float = FALSE,
  dict = turnout_dict_reduced,
  digits = 3,
  fitstat = ~ n + r2 + wr2,
  
  signif.code = c("***" = 0.01, "**" = 0.05, "*" = 0.10),
  
  style.tex = style.tex(
    main = "aer",
    depvar.title = "",
    fixef.title = "",
    stats.title = "",
    tablefoot = FALSE),
  
  fontsize = "small",
  adjustbox = "max width=\\textwidth",
  
  tex = TRUE,
  file = here("tables", "first_stage_turnout.tex"),
  replace = TRUE)


# Create table IV first stage turnout 

etable(iv_models_splits,
  
  stage = 1,
  
  headers = list(
    " " = c("Baseline", "Age 65+", "Age 65+",
      "Income", "Income",
      "Early Voting", "Early Voting"),
    " " = c("Full",
      "Low", "High",
      "Low", "High",
      "Low", "High")),
  
  dict = c(
    turnout_lag = "Lagged Turnout",
    snowfall_lag = "Lagged Election-Day Snowfall (mm)",
    snowfall_mm = "Election-Day Snowfall (mm)",
    longterm_snow_mean = "Long-Term Mean Snowfall",
    longterm_snow_sd = "Long-Term Snowfall SD",
    fips = "County",
    year = "Year",
    state_fips = "State"),
  
  digits = 3,
  fitstat = ~ n + r2 + wr2,
  
  signif.code = c("***" = 0.01, "**" = 0.05, "*" = 0.10),
  
  style.tex = style.tex(
    main = "aer",
    depvar.title = "",
    fixef.title = "",
    stats.title = "",
    tablefoot = FALSE),
  
  fontsize = "scriptsize",
  adjustbox = "max width=\\textwidth",
  
  float = FALSE,
  tex = TRUE,
  file = here("tables", "iv_first_stage_turnout.tex"),
  replace = TRUE)


# Create table IV second stage turnout 

etable(iv_models_splits,
  
  stage = 2,
  
  headers = list(
    " " = c("Baseline",
      "Age 65+", "Age 65+",
      "Income", "Income",
      "Early Voting", "Early Voting"),
    " " = c(
      "Full",
      "Low", "High",
      "Low", "High",
      "Low", "High")),
  
  dict = iv_dict_splits,
  digits = 3,
  fitstat = ~ n + ivf1 + ivwald1,
  
  signif.code = c("***" = 0.01, "**" = 0.05, "*" = 0.10),
  
  style.tex = style.tex(
    main = "aer",
    depvar.title = "",
    fixef.title = "",
    stats.title = "",
    tablefoot = FALSE),
  
  fontsize = "scriptsize",
  adjustbox = "max width=\\textwidth",
  
  float = FALSE,
  tex = TRUE,
  file = here("tables", "second_stage_turnout.tex"),
  replace = TRUE)


# Create table OLS republican vote share 
etable(m1_rep, m2_rep, m3_rep, m4_rep, m5_rep,
  
  headers = c(
    "Baseline",
    "Age",
    "Income",
    "Early Voting",
    "Full"),
  
  dict = rep_dict_reduced,
  digits = 3,
  fitstat = ~ n + r2 + wr2,
  
  signif.code = c(
    "***" = 0.01,
    "**" = 0.05,
    "*" = 0.10
  ),
  
  style.tex = style.tex(
    main = "aer",
    depvar.title = "",
    fixef.title = "",
    stats.title = "",
    tablefoot = FALSE
  ),
  
  fontsize = "small",
  adjustbox = "max width=\\textwidth",
  
  float = FALSE,
  tex = TRUE,
  file = here("tables", "first_stage_republican.tex"),
  replace = TRUE
)

# Create table IV first stage republican vote share 
etable(iv_models_rep_splits,
  
  stage = 1,
  
  headers = list(" " = c("Baseline", "Age 65+", "Age 65+",
      "Income", "Income",
      "Early Voting", "Early Voting"),
    " " = c("Full",
      "Low", "High",
      "Low", "High",
      "Low", "High")),
  
  dict = c(
    rep_vote_share_lag = "Lagged Republican Vote Share",
    snowfall_lag = "Lagged Election-Day Snowfall (mm)",
    snowfall_mm = "Election-Day Snowfall (mm)",
    longterm_snow_mean = "Long-Term Mean Snowfall",
    longterm_snow_sd = "Long-Term Snowfall SD",
    fips = "County",
    year = "Year",
    state_fips = "State"),
  
  digits = 3,
  fitstat = ~ n + r2 + wr2,
  
  signif.code = c("***" = 0.01, "**" = 0.05, "*" = 0.10),
  
  style.tex = style.tex(
    main = "aer",
    depvar.title = "",
    fixef.title = "",
    stats.title = "",
    tablefoot = FALSE),
  
  fontsize = "scriptsize",
  adjustbox = "max width=\\textwidth",
  
  float = FALSE,
  tex = TRUE,
  file = here("tables", "iv_first_stage_republican.tex"),
  replace = TRUE)

# Create table IV second stage republican vote share 
etable(iv_models_rep_splits,
  
  stage = 2,
  
  headers = list(
    " " = c(
      "Baseline",
      "Age 65+", "Age 65+",
      "Income", "Income",
      "Early Voting", "Early Voting"
    ),
    " " = c(
      "Full",
      "Low", "High",
      "Low", "High",
      "Low", "High")),
  
  dict = iv_dict_rep_splits,
  digits = 3,
  fitstat = ~ n + ivf1 + ivwald1,
  
  signif.code = c(
    "***" = 0.01,
    "**" = 0.05,
    "*" = 0.10),
  
  style.tex = style.tex(
    main = "aer",
    depvar.title = "",
    fixef.title = "",
    stats.title = "",
    tablefoot = FALSE),
  
  fontsize = "scriptsize",
  adjustbox = "max width=\\textwidth",
  
  float = FALSE,
  tex = TRUE,
  file = here("tables", "second_stage_republican.tex"),
  replace = TRUE)