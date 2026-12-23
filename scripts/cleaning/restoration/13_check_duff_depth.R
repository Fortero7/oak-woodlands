# Check cleaned restoration duff depth data for errors

library(tidyverse)
library(here)

source(here("scripts", "cleaning", "restoration", "12_clean_duff_depth.R"))

#### 2025 ----

# Plots with data at each site, out of 16
duff_depth_2025 |>
  distinct(site, treatment) |>
  count(site, name = "plots")

# Plots without quadrants 1 to 4 listed once each
duff_depth_2025 |>
  group_by(site, treatment) |>
  summarise(
    quadrants = paste(sort(quadrant), collapse = ","),
    .groups = "drop"
  ) |>
  filter(quadrants != "1,2,3,4") |>
  print(n = Inf)

# Missing depths
duff_depth_2025 |>
  filter(is.na(depth)) |>
  select(row, site, treatment, quadrant, Depth, Comments) |>
  print(n = Inf, width = Inf)

# Shallowest and deepest
duff_depth_2025 |>
  arrange(depth) |>
  filter(!is.na(depth)) |>
  slice(1:10, (n() - 9):n()) |>
  select(row, site, treatment, quadrant, depth, Comments) |>
  print(n = Inf, width = Inf)

# Average depth by site
duff_depth_2025 |>
  group_by(site) |>
  summarise(
    average = mean(depth, na.rm = TRUE),
    lowest = min(depth, na.rm = TRUE),
    highest = max(depth, na.rm = TRUE)
  )

# Notes and collected column
duff_depth_2025 |>
  filter(!is.na(Comments) | !is.na(Collected)) |>
  select(row, site, treatment, quadrant, depth, Collected, Comments) |>
  print(n = Inf, width = Inf)