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

#### 2026 ----

# Transect and size class combinations in each plot, out of 8
small_midstory_2026 |>
  summarise(done = n_distinct(paste(transect, size_class)), .by = c(site, treatment)) |>
  pivot_wider(names_from = site, values_from = done) |>
  arrange(treatment) |>
  print(n = Inf)

# Species codes used in each year
full_join(
  small_midstory_2025 |> count(species, name = "rows_2025"),
  small_midstory_2026 |> count(species, name = "rows_2026"),
  by = "species"
) |>
  arrange(species) |>
  print(n = Inf)

# Species without a count, or counts without a species
small_midstory_2026 |>
  filter(!empty, is.na(species) | is.na(count)) |>
  print(n = Inf, width = Inf)

# Species entered twice in the same transect and size class
small_midstory_2026 |>
  filter(!empty) |>
  filter(n() > 1, .by = c(site, treatment, transect, size_class, species)) |>
  arrange(site, treatment, transect, size_class) |>
  print(n = Inf, width = Inf)

# Laurel stems in transects counted in both years
laurel <- bind_rows(
  `2025` = small_midstory_2025 |>
    select(site, treatment, transect, size_class, species, count),
  `2026` = small_midstory_2026 |>
    select(site, treatment, transect, size_class, species, count),
  .id = "year"
) |>
  summarise(
    stems = sum(count[species %in% "kallat"], na.rm = TRUE),
    .by = c(year, site, treatment, transect, size_class)
  ) |>
  pivot_wider(names_from = year, values_from = stems, names_prefix = "stems_") |>
  filter(!is.na(stems_2025), !is.na(stems_2026)) |>
  summarise(
    transects = n_distinct(transect),
    stems_2025 = sum(stems_2025),
    stems_2026 = sum(stems_2026),
    .by = c(site, treatment)
  ) |>
  mutate(ratio = round(stems_2026 / stems_2025, 1))

laurel |>
  filter(stems_2025 >= 20 | stems_2026 >= 20) |>
  arrange(site, desc(ratio)) |>
  print(n = Inf)