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

#### 2026 ----

# Quadrants in each plot, out of 4
duff_depth_2026 |>
  distinct(site, treatment, quadrant) |>
  count(site, treatment) |>
  pivot_wider(names_from = site, values_from = n) |>
  arrange(treatment) |>
  print(n = Inf)

# Quadrants listed more than once
duff_depth_2026 |>
  filter(n() > 1, .by = c(site, treatment, quadrant)) |>
  print(n = Inf)

# Missing depths
duff_depth_2026 |>
  filter(is.na(depth)) |>
  select(site, plot, quadrant, depth, comments)

# Shallowest and deepest
duff_depth_2026 |>
  filter(!is.na(depth)) |>
  arrange(depth) |>
  slice(1:10, (n() - 9):n()) |>
  select(site, treatment, quadrant, depth, comments) |>
  print(n = Inf)

# Average depth by site in quadrants measured in both years
inner_join(
  duff_depth_2025 |> select(site, treatment, quadrant, depth_2025 = depth),
  duff_depth_2026 |> select(site, treatment, quadrant, depth_2026 = depth),
  by = c("site", "treatment", "quadrant")
) |>
  filter(!is.na(depth_2025), !is.na(depth_2026)) |>
  summarise(
    quadrants = n(),
    depth_2025 = round(mean(depth_2025), 2),
    depth_2026 = round(mean(depth_2026), 2),
    .by = site
  )