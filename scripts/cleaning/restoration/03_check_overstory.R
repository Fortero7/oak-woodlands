# Check cleaned restoration overstory data for tree-level errors

library(tidyverse)
library(here)

# Run the cleaning script to get the current data
source(here("scripts", "cleaning", "restoration", "02_clean_overstory.R"))

# Combine years for checking
overstory_check <- bind_rows(
  `2025` = overstory_2025 |>
    select(site, treatment, tag_id, species, dbh, comments = Comments),
  `2026` = overstory_2026 |>
    select(site, treatment, tag_id, species, dbh, comments),
  .id = "year"
)

# Tags used more than once at a site in the same year
overstory_check |>
  filter(!is.na(tag_id)) |>
  group_by(year, site, tag_id) |>
  filter(n() > 1) |>
  ungroup() |>
  arrange(year, site, tag_id) |>
  print(n = Inf, width = Inf)

# Species codes used in each year
overstory_check |>
  count(year, species) |>
  pivot_wider(names_from = year, values_from = n) |>
  arrange(species) |>
  print(n = Inf)

# Trees with missing species, or an unusual DBH
overstory_check |>
  filter(is.na(species) | dbh < 4.5 | dbh > 26) |>
  arrange(year, dbh) |>
  print(n = Inf, width = Inf)

# Match trees between years
overstory_matched <- overstory_check |>
  filter(!is.na(tag_id)) |>
  pivot_wider(
    id_cols = c(site, tag_id),
    names_from = year,
    values_from = c(treatment, species, dbh, comments)
  )

# Trees with a different plot or species in each year
overstory_matched |>
  filter(treatment_2025 != treatment_2026 | species_2025 != species_2026) |>
  select(site, tag_id, starts_with("treatment"), starts_with("species"), comments_2026) |>
  print(n = Inf, width = Inf)

# Trees that changed by more than 1 inch between years
overstory_matched |>
  mutate(change = dbh_2026 - dbh_2025) |>
  filter(abs(change) > 1) |>
  arrange(change) |>
  select(
    site, treatment_2026, tag_id, species_2026,
    dbh_2025, dbh_2026, change, comments_2026
  ) |>
  print(n = Inf, width = Inf)