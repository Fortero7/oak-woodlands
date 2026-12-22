# Check cleaned restoration seedling data for errors

library(tidyverse)
library(here)

source(here("scripts", "cleaning", "restoration", "08_clean_seedlings.R"))

#### 2025 ----

# Missing quadrats in each subplot
seedlings_2025 |>
  distinct(site, treatment) |>
  expand_grid(subplot = as.character(1:4), quadrat = as.character(1:4)) |>
  anti_join(seedlings_2025, by = c("site", "treatment", "subplot", "quadrat")) |>
  group_by(site, treatment, subplot) |>
  summarise(missing = paste(quadrat, collapse = ","), .groups = "drop") |>
  print(n = Inf)

# Species listed more than once in the same quadrat
seedlings_2025 |>
  group_by(site, treatment, subplot, quadrat, species) |>
  filter(n() > 1) |>
  ungroup() |>
  arrange(site, treatment, subplot, quadrat, species) |>
  select(row, site, treatment, subplot, quadrat, species, count, Date, Crew) |>
  print(n = Inf, width = Inf)

# Missing or zero counts for a listed species
seedlings_2025 |>
  filter(!empty, is.na(count) | count == 0) |>
  select(row, site, treatment, subplot, quadrat, species, Count, entry_note) |>
  print(n = Inf, width = Inf)

# Species codes
seedlings_2025 |>
  filter(!empty) |>
  group_by(species) |>
  summarise(records = n(), stems = sum(count)) |>
  print(n = Inf)