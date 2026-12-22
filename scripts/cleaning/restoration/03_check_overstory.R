# Check cleaned restoration overstory data for tree-level errors

library(tidyverse)
library(here)

# Run the cleaning script to get the current data
source(here("scripts", "cleaning", "restoration", "02_clean_overstory.R"))

# Load 2026, which hasn't been cleaned yet
overstory_2026 <- read_csv(
  here("data", "extracted", "restoration", "2026", "vegetation_overstory.csv"),
  col_types = cols(.default = "c")
) |>
  rename_with(str_to_lower)

# Tags that aren't plain numbers
overstory_2025 |>
  filter(str_detect(tag_id, "[^0-9]")) |>
  select(row, site, treatment, tag_id, species, dbh, Comments) |>
  print(n = Inf, width = Inf)

# Tags used more than once at a site
overstory_2025 |>
  filter(!is.na(tag_id)) |>
  group_by(site, tag_id) |>
  filter(n() > 1) |>
  ungroup() |>
  arrange(site, tag_id) |>
  select(row, site, treatment, tag_id, species, dbh, Comments) |>
  print(n = Inf, width = Inf)

# Species codes used in each year
overstory_2025 |>
  count(species, name = "trees_2025") |>
  full_join(
    overstory_2026 |> count(species, name = "trees_2026"),
    by = "species"
  ) |>
  arrange(species) |>
  print(n = Inf)

# Missing DBH
overstory_2025 |>
  filter(is.na(dbh)) |>
  select(row, site, treatment, tag_id, species, dbh, Comments) |>
  print(n = Inf, width = Inf)

# Smallest and largest trees
overstory_2025 |>
  arrange(dbh) |>
  slice(1:10, (n() - 9):n()) |>
  filter(!is.na(dbh)) |>
  select(row, site, treatment, tag_id, species, dbh, Comments) |>
  print(n = Inf, width = Inf)

# Trees that changed by more than 1 inch between years
overstory_2025 |>
  inner_join(
    overstory_2026 |>
      mutate(
        tag_id = str_remove(tag, "\\.0$"),
        dbh_2026 = as.numeric(na_if(dbh, "."))
      ) |>
      filter(!is.na(tag_id), tag_id != ".") |>
      select(site, tag_id, species_2026 = species, dbh_2026),
    by = c("site", "tag_id")
  ) |>
  mutate(change = dbh_2026 - dbh) |>
  filter(abs(change) > 1) |>
  arrange(change) |>
  select(row, site, treatment, tag_id, species, species_2026, dbh, dbh_2026, change) |>
  print(n = Inf, width = Inf)