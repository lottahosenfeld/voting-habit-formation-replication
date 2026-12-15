#appendix 
#install packages if not installed and load them
packages <- c("dplyr", "tidyr", "knitr", "here",
              "marginaleffects", "ggplot2", "scales", "fixest")

missing_packages <- packages[!packages %in% installed.packages()[, "Package"]]

if (length(missing_packages) > 0) {
  install.packages(missing_packages, repos = "https://cloud.r-project.org")}

library(dplyr)
library(tidyr)
library(knitr)
library(here)
library(marginaleffects)
library(ggplot2)
library(scales)
library(fixest)

# create output directories
dir.create(here("tables"), showWarnings = FALSE, recursive = TRUE)
dir.create(here("figures"), showWarnings = FALSE, recursive = TRUE)

desc_vars <- c("turnout", "rep_vote_share",
  "snowfall_mm", "longterm_snow_mean",
  "longterm_snow_sd",
  "share_65plus",
  "log_income_pc",
  "avg_early_share")

descriptive_subsamples <- bind_rows(
  iv_samples_rep,
  .id = "Subsample") %>%
  filter(Subsample != "Full Sample") %>%
  group_by(Subsample) %>%
  summarise(
    across(
      all_of(desc_vars),
      ~ sprintf(
        "%.2f (%.2f)",
        mean(.x, na.rm = TRUE),
        sd(.x, na.rm = TRUE))),
    Observations = as.character(n()),
    Counties = as.character(n_distinct(fips)),
    .groups = "drop") %>%
  pivot_longer(
    cols = -Subsample,
    names_to = "Variable",
    values_to = "Value") %>%
  pivot_wider(
    names_from = Subsample,
    values_from = Value) %>%
  select(
    Variable,
    `Low Age`,
    `High Age`,
    `Low Income`,
    `High Income`,
    `Low Early Voting`,
    `High Early Voting`)

View(descriptive_subsamples)

print(descriptive_subsamples, n = Inf, width = Inf)

kable(
  descriptive_subsamples,
  format = "latex",
  booktabs = TRUE,
  row.names = FALSE,
  align = c("l", rep("c", 6))) %>%
  writeLines(
    here("tables", "descriptive_subsamples.tex"))

#Table: marginal effects rep 

# Define income range (5th to 95th percentile)

income_range_rep <- seq(
  quantile(data_party_common_reduced$log_income_pc, 0.05, na.rm = TRUE),
  quantile(data_party_common_reduced$log_income_pc, 0.95, na.rm = TRUE),
  length.out = 100
)

# Calculate marginal effects

me_income_rep <- slopes(
  m3_rep,
  variables = "snowfall_mm",
  newdata = datagrid(
    model = m3_rep,
    log_income_pc = income_range_rep
  ),
  vcov = vcov(m3_rep, cluster = ~state_fips),
  conf_level = 0.95
)

# Convert log income back to US dollars

me_income_rep <- as.data.frame(me_income_rep) %>%
  mutate(
    income_pc = exp(log_income_pc)
  )

plot_income_rep <- ggplot(
  me_income_rep,
  aes(x = income_pc, y = estimate)
) +
  geom_ribbon(
    aes(ymin = conf.low, ymax = conf.high),
    fill = "grey70",
    alpha = 0.5
  ) +
  geom_hline(
    yintercept = 0,
    linetype = "dashed",
    color = "black"
  ) +
  geom_line(
    color = "black",
    linewidth = 0.9
  ) +
  scale_x_continuous(
    labels = label_dollar(accuracy = 1)
  ) +
  labs(
    x = "Personal Income per Capita",
    y = "Marginal Effect of Snowfall (pp/mm)"
  ) +
  theme_classic(base_size = 12)

plot_income_rep


ggsave(
  filename = here(
    "figures",
    "marginal_effects_republican_income.pdf"
  ),
  plot = plot_income_rep,
  width = 7,
  height = 4.5,
  units = "in"
)

#robustness check 
iv_turnout_robust <- feols(
  turnout ~ snowfall_mm |
    fips + year |
    turnout_lag ~ snowfall_lag,
  data = iv_samples[["Full Sample"]],
  cluster = ~state_fips
)

iv_rep_robust <- feols(
  rep_vote_share ~ snowfall_mm |
    fips + year |
    rep_vote_share_lag ~ snowfall_lag,
  data = iv_samples_rep[["Full Sample"]],
  cluster = ~state_fips
)

etable(
  iv_models_splits[[1]],
  iv_turnout_robust,
  iv_models_rep_splits[[1]],
  iv_rep_robust,
  stage = 2,
  headers = c(
    "Baseline",
    "Without Controls",
    "Baseline",
    "Without Controls"
  ),
  fitstat = ~n + ivf1 + ivwald1,
  digits = 3
)


etable(
  iv_models_splits[[1]],
  iv_turnout_robust,
  iv_models_rep_splits[[1]],
  iv_rep_robust,
  
  stage = 2,
  depvar = FALSE,
  
  headers = list(
    " " = c(
      "Voter Turnout",
      "Voter Turnout",
      "Republican Vote Share",
      "Republican Vote Share"
    ),
    " " = c(
      "Baseline",
      "Without Controls",
      "Baseline",
      "Without Controls"
    )
  ),
  
  dict = c(
    turnout_lag = "Lagged Turnout (IV)",
    rep_vote_share_lag = "Lagged Republican Vote Share (IV)",
    fit_turnout_lag = "Lagged Turnout (IV)",
    fit_rep_vote_share_lag = "Lagged Republican Vote Share (IV)",
    snowfall_mm = "Election-Day Snowfall (mm)",
    longterm_snow_mean = "Long-Term Mean Snowfall",
    longterm_snow_sd = "Long-Term Snowfall SD",
    fips = "County FE",
    year = "Year FE",
    state_fips = "State"
  ),
  
  fitstat = ~n + ivf1 + ivwald1,
  digits = 3,
  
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
  
  fontsize = "scriptsize",
  adjustbox = "max width=\\textwidth",
  float = FALSE,
  tex = TRUE,
  file = here("tables", "robustness_weather_controls.tex"),
  replace = TRUE
)


#snowfall frequency table
snowfall_frequency <- data_common_reduced %>%
  group_by(fips) %>%
  summarise(
    n_elections = n_distinct(year),
    n_snowfall = sum(snowfall_mm > 0, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  filter(n_elections == 5) %>%
  count(n_snowfall, name = "counties") %>%
  tidyr::complete(n_snowfall = 0:5,
                  fill = list(counties = 0)) %>%
  mutate(
    share = round(counties / sum(counties) * 100, 2)
  )

dir.create(here("tables"), showWarnings = FALSE)

snowfall_frequency %>%
  rename(
    "Number of Elections with Snowfall" = n_snowfall,
    "Number of Counties" = counties,
    "Share of Counties (%)" = share
  ) %>%
  kable(
    format = "latex",
    booktabs = TRUE,
    row.names = FALSE,
    digits = 2,
    align = c("c", "c", "c")
  ) %>%
  writeLines(here("tables", "snowfall_frequency.tex"))

View(snowfall_frequency)
