# Check cleaned restoration small midstory data for errors

library(tidyverse)
library(here)

source(here("scripts", "cleaning", "restoration", "06_clean_small_midstory.R"))

#### 2025 ----

# Plots without all four transects
small_midstory_2025 |>
  group_by(site, treatment) |>
  summarise(
    transects = paste(sort(unique(transect)), collapse = ","),
    .groups = "drop"
  ) |>
  filter(transects != "1,2,3,4") |>
  print(n = Inf)

# Species listed more than once in the same transect and size class
small_midstory_2025 |>
  filter(!empty) |>
  group_by(site, treatment, transect, size_class, species) |>
  filter(n() > 1) |>
  ungroup() |>
  arrange(site, treatment, transect, size_class, species) |>
  select(row, site, treatment, transect, size_class, species, count, Comments) |>
  print(n = Inf, width = Inf)

# Missing or zero counts for a listed species
small_midstory_2025 |>
  filter(!empty, is.na(count) | count == 0) |>
  select(row, site, treatment, transect, size_class, species, Count, Comments) |>
  print(n = Inf, width = Inf)

# Species codes
small_midstory_2025 |>
  filter(!empty) |>
  group_by(species) |>
  summarise(records = n(), stems = sum(count, na.rm = TRUE)) |>
  print(n = Inf)

# Highest counts
small_midstory_2025 |>
  slice_max(count, n = 10) |>
  select(row, site, treatment, transect, size_class, species, count, Comments) |>
  print(n = Inf, width = Inf)

# Notes left during data entry
small_midstory_2025 |>
  filter(!is.na(Comments)) |>
  count(site, Plot, Comments) |>
  print(n = Inf, width = Inf)