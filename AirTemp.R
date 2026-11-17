library(dplyr)
library(ggplot2)
library(lubridate)

air_temp = read.csv("Temperature/GEE/SA_loggers_ERA5Land_DailyTemp_min_max_2020_2025.csv",header=T)

# Select stations and years
selected_stations <- c(
  "Fessenden010",
  "Johnson010",
  "GuadalupeMain010"
)

air_plot <- air_temp %>%
  mutate(date = as.Date(date)) %>%
  filter(
    stationID %in% selected_stations,
    year(date) %in% 2021:2024
  )

ggplot(air_plot, aes(x = date)) +
  geom_ribbon(
    aes(ymin = air_min, ymax = air_max),
    fill = "lightblue",
    alpha = 0.4
  ) +
  geom_line(
    aes(y = air_mean),
    color = "blue",
    linewidth = 0.5
  ) +
  facet_wrap(~stationID, ncol = 1) +
  labs(
    title = "ERA5-Land Daily Air Temperature",
    subtitle = "Daily mean and minimum–maximum range (2021–2024)",
    x = "Date",
    y = "Air temperature (°C)"
  ) +
  theme_minimal()
