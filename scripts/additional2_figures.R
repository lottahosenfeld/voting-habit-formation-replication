#install packages if not installed and load them
# Install required packages if not already installed

packages <- c("dplyr", "ggplot2", "sf", "stringr", "here", "scales", "marginaleffects", "patchwork")

missing_packages <- packages[!packages %in% installed.packages()[, "Package"]]

if (length(missing_packages) > 0) {
  install.packages(missing_packages, repos = "https://cloud.r-project.org")
}

library(dplyr)
library(ggplot2)
library(sf)
library(stringr)
library(here)
library(marginaleffects)
library(patchwork)

#create figure 1: Frequency of Election-Day Snowfall, 2008–2024 
# Create directory for figures
dir.create(here("figures"), showWarnings = FALSE)

# Election years
election_years <- c(2008, 2012, 2016, 2020, 2024)

# Prepare county geometries
counties_map <- counties_contiguous %>%
  mutate(
    fips = str_pad(as.character(GEOID), 5, pad = "0")
  ) %>%
  select(fips, geometry) %>%
  st_transform(5070)


# Calculate snowfall frequency by county
snowfall_frequency <- data_firststage %>%
  mutate(
    fips = str_pad(as.character(fips), 5, pad = "0")
  ) %>%
  filter(year %in% election_years) %>%
  group_by(fips) %>%
  summarise(
    n_elections = n_distinct(
      year[is.finite(snowfall_mm)]
    ),
    snow_elections = n_distinct(
      year[is.finite(snowfall_mm) & snowfall_mm > 0]
    ),
    .groups = "drop"
  ) %>%
  mutate(
    snow_elections = if_else(
      n_elections == 5,
      snow_elections,
      NA_integer_
    )
  )

# Inspect snowfall frequency
snowfall_frequency %>%
  count(snow_elections)

# Merge snowfall frequency with county geometries
map_snowfall_data <- counties_map %>%
  left_join(snowfall_frequency, by = "fips") %>%
  mutate(
    snow_category = if_else(
      is.na(snow_elections),
      "Missing data",
      as.character(snow_elections)
    ),
    snow_category = factor(
      snow_category,
      levels = c("0", "1", "2", "3", "4", "5",
                 "Missing data")))


# Create snowfall frequency map

map_snowfall <- ggplot(map_snowfall_data) +
  
  geom_sf(
    aes(fill = snow_category),
    color = "grey65",
    linewidth = 0.06
  ) +
  
  scale_fill_manual(
    name = "Number of elections with snowfall",
    values = c(
      "0" = "#FFFFFF",
      "1" = "#9ECAE1",
      "2" = "#6BAED6",
      "3" = "#3182BD",
      "4" = "#08519C",
      "5" = "#041E42",
      "Missing data" = "#969696"
    ),
    drop = FALSE
  ) +
  
  coord_sf(datum = NA) +
  
  theme_void(base_size = 12) +
  
  guides(
    fill = guide_legend(
      nrow = 1,
      title.position = "top",
      title.hjust = 0.5
    )
  ) +
  
  theme(
    legend.position = "bottom",
    legend.title = element_text(size = 11),
    legend.text = element_text(size = 10),
    legend.key.width = grid::unit(0.7, "cm"),
    legend.key.height = grid::unit(0.4, "cm"),
    plot.background = element_rect(
      fill = "white",
      color = NA
    ),
    plot.margin = margin(5, 5, 5, 5)
  )

# Display map

print(map_snowfall)

# Export snowfall map

ggsave(
  filename = here("figures", "snowfall_frequency_map.pdf"),
  plot = map_snowfall,
  device = "pdf",
  width = 10,
  height = 6.5,
  units = "in",
  bg = "white")

#create figure 2: Average Republican Vote Share (% of CVAP), 2008–2024
# Calculate average Republican vote share independently of regression sample restrictions

republican_counties <- party_share_history %>%
  mutate(
    fips = str_pad(as.character(fips), 5, pad = "0")
  ) %>%
  filter(
    year %in% c(2008, 2012, 2016, 2020, 2024),
    is.finite(rep_vote_share),
    between(rep_vote_share, 0, 100)
  ) %>%
  group_by(fips) %>%
  summarise(
    avg_rep_vote_share = mean(rep_vote_share),
    n_elections = n_distinct(year),
    .groups = "drop"
  )

# Inspect county-level averages

summary(republican_counties$avg_rep_vote_share)

# Merge Republican vote shares with county geometries

map_republican_data <- counties_map %>%
  left_join(republican_counties, by = "fips")


# create map

map_republican <- ggplot(map_republican_data) +
  
  geom_sf(
    aes(fill = avg_rep_vote_share),
    color = "grey65",
    linewidth = 0.06
  ) +
  
  scale_fill_gradientn(
    name = "Average Republican Vote Share (% of CVAP)",
    colours = c(
      "#FFF5F0",
      "#FCBBA1",
      "#FB6A4A",
      "#CB181D",
      "#67000D"
    ),
    limits = range(
      map_republican_data$avg_rep_vote_share,
      na.rm = TRUE
    ),
    breaks = scales::breaks_pretty(n = 6),
    na.value = "#BDBDBD"
  ) +
  
  coord_sf(datum = NA) +
  
  theme_void(base_size = 12) +
  
  guides(
    fill = guide_colorbar(
      title.position = "top",
      title.hjust = 0.5,
      barwidth = grid::unit(10, "cm"),
      barheight = grid::unit(0.4, "cm")
    )
  ) +
  
  theme(
    legend.position = "bottom",
    legend.title = element_text(size = 11),
    legend.text = element_text(size = 10),
    plot.background = element_rect(
      fill = "white",
      color = NA
    ),
    plot.margin = margin(5, 5, 5, 5)
  )

# Display map

print(map_republican)

# Export Republican vote share map

ggsave(
  filename = here("figures", "republican_vote_share_map.pdf"),
  plot = map_republican,
  device = "pdf",
  width = 10,
  height = 6.5,
  units = "in",
  bg = "white"
)


system2("open", shQuote(here("figures")))

#create marginal effects table turnout
#marginal effects stuff
# define range of age composition

age_range <- seq(
  quantile(data_common_reduced$share_65plus, 0.05),
  quantile(data_common_reduced$share_65plus, 0.95),
  length.out = 100)

# Define range of personal income

income_range <- seq(
  quantile(data_common_reduced$log_income_pc, 0.05),
  quantile(data_common_reduced$log_income_pc, 0.95),
  length.out = 100
)

# clustered variance-covariance matrices for marginal effects age

vcov_age <- vcov(
  m2_reduced,
  cluster = ~state_fips)

vcov_income <- vcov(
  m3_reduced,
  cluster = ~state_fips)


# marginal effects age 

me_age <- slopes(
  m2_reduced,
  variables = "snowfall_mm",
  newdata = datagrid(
    model = m2_reduced,
    share_65plus = age_range
  ),
  vcov = vcov_age,
  conf_level = 0.95
)


# Marginal effects personal income
me_income <- slopes(
  m3_reduced,
  variables = "snowfall_mm",
  newdata = datagrid(
    model = m3_reduced,
    log_income_pc = income_range),
  vcov = vcov_income,
  conf_level = 0.95)

View(as.data.frame(me_age))
View(as.data.frame(me_income))

plot_age <- ggplot(
  as.data.frame(me_age),
  aes(x = share_65plus,
      y = estimate)) +
  
  geom_ribbon(
    aes(
      ymin = conf.low,
      ymax = conf.high
    ),
    fill = "grey75",
    alpha = 0.5
  ) +
  
  geom_hline(
    yintercept = 0,
    linetype = "dashed",
    color = "grey40"
  ) +
  
  geom_line(
    color = "black",
    linewidth = 0.9
  ) +
  
  labs(
    title = "Panel A: Age Composition",
    x = "Population Aged 65+ (%)",
    y = "Marginal Effect of Snowfall (pp/mm)"
  ) +
  
  theme_classic(base_size = 12) +
  
  theme(
    plot.title = element_text(
      face = "bold", hjust = 0.5,
      size = 12))

plot_age

plot_income <- ggplot(
  as.data.frame(me_income),
  aes(
    x = exp(log_income_pc),
    y = estimate)) +
  
  geom_ribbon(
    aes(ymin = conf.low,
        ymax = conf.high),
    fill = "grey75",
    alpha = 0.5) +
  
  geom_hline(
    yintercept = 0,
    linetype = "dashed",
    color = "grey40") +
  
  geom_line(color = "black", linewidth = 0.9) +
  
  scale_x_continuous(labels = scales::label_dollar()) +
  
  labs(title = "Panel B: Personal Income",
       x = "Personal Income per Capita (USD)",
       y = "Marginal Effect of Snowfall (pp/mm)") +
  
  theme_classic(base_size = 12) +
  
  theme(plot.title = element_text(face = "bold", hjust = 0.5,
                                  size = 12))

plot_income

#combine plots 
# Common y-axis range

common_ylim <- range(
  me_age$conf.low,
  me_age$conf.high,
  me_income$conf.low,
  me_income$conf.high,
  0,
  na.rm = TRUE)

# Apply common y-axis range

plot_age <- plot_age +
  coord_cartesian(ylim = common_ylim)

plot_income <- plot_income +
  coord_cartesian(ylim = common_ylim)

# Combine both panels

plot_marginal_effects <- plot_age + plot_income

plot_marginal_effects

#export 
# Export marginal effects figure

ggsave(filename = here("figures",
                       "marginal_effects_turnout.pdf"),
       plot = plot_marginal_effects,
       width = 10,
       height = 4,
       units = "in")

