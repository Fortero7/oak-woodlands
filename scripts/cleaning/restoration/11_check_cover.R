# Check cleaned restoration understory cover data for errors

library(tidyverse)
library(here)

source(here("scripts", "cleaning", "restoration", "10_clean_cover.R"))

#### 2025 ----

# Missing quadrats in each subplot
cover_2025 |>
  distinct(site, treatment) |>
  expand_grid(subplot = as.character(1:4), quadrat = as.character(1:4)) |>
  anti_join(cover_2025, by = c("site", "treatment", "subplot", "quadrat")) |>
  group_by(site, treatment, subplot) |>
  summarise(missing = paste(quadrat, collapse = ","), .groups = "drop") |>
  print(n = Inf)

# Quadrats listed more than once
cover_2025 |>
  group_by(site, treatment, subplot, quadrat) |>
  filter(n() > 1) |>
  ungroup() |>
  select(row, site, treatment, subplot, quadrat, Date, Crew) |>
  print(n = Inf, width = Inf)

# Cover values that are missing, not numbers, or outside 0 to 100
cover_2025 |>
  pivot_longer(Trees:Litter, names_to = "type", values_to = "cover") |>
  mutate(value = suppressWarnings(as.numeric(cover))) |>
  filter(is.na(value) | value < 0 | value > 100) |>
  select(row, site, treatment, subplot, quadrat, type, cover, Comments) |>
  print(n = Inf, width = Inf)

# Range of each cover type
cover_2025 |>
  pivot_longer(Trees:Litter, names_to = "type", values_to = "cover") |>
  mutate(value = suppressWarnings(as.numeric(cover))) |>
  group_by(type) |>
  summarise(
    lowest = min(value, na.rm = TRUE),
    average = mean(value, na.rm = TRUE),
    highest = max(value, na.rm = TRUE),
    zeros = sum(value == 0, na.rm = TRUE)
  ) |>
  print()

#### 2026 ----

# Quadrats in each plot, out of 16
cover_2026 |>
  distinct(site, treatment, subplot, quadrat) |>
  count(site, treatment) |>
  pivot_wider(names_from = site, values_from = n) |>
  arrange(treatment) |>
  print(n = Inf)

# Quadrats listed more than once
cover_2026 |>
  filter(n() > 1, .by = c(site, treatment, subplot, quadrat)) |>
  arrange(site, treatment, subplot, quadrat) |>
  print(n = Inf, width = Inf)

# Cover values that are missing or outside 0 to 100
cover_2026 |>
  pivot_longer(trees:litter, names_to = "type", values_to = "cover") |>
  filter(is.na(cover) | cover < 0 | cover > 100) |>
  select(row, site, treatment, subplot, quadrat, type, cover, comments) |>
  print(n = Inf, width = Inf)

# Average cover by site in quadrats sampled in both years
bind_rows(
  `2025` = cover_2025 |>
    rename_with(str_to_lower, Trees:Litter) |>
    select(site, treatment, subplot, quadrat, trees:litter),
  `2026` = cover_2026 |>
    select(site, treatment, subplot, quadrat, trees:litter),
  .id = "year"
) |>
  filter(n_distinct(year) == 2, .by = c(site, treatment, subplot, quadrat)) |>
  summarise(
    quadrats = n(),
    across(trees:litter, \(x) round(mean(x, na.rm = TRUE), 1)),
    .by = c(site, year)
  ) |>
  arrange(site, year) |>
  print(n = Inf, width = Inf)