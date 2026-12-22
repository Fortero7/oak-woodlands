# Check cleaned restoration large midstory data for tree-level errors

library(tidyverse)
library(here)

source(here("scripts", "cleaning", "restoration", "04_clean_large_midstory.R"))

#### 2025 ----

# Load 2026, which hasn't been cleaned yet
large_midstory_2026 <- read_csv(
  here("data", "extracted", "restoration", "2026", "vegetation_large_midstory.csv"),
  col_types = cols(.default = "c")
) |>
  rename_with(str_to_lower)

# Tags that aren't plain numbers
large_midstory_2025 |>
  filter(str_detect(tag_id, "[^0-9]")) |>
  select(row, site, treatment, subplot, tag_id, species, dbh, Comments) |>
  print(n = Inf, width = Inf)

# Tags used more than once at a site
large_midstory_2025 |>
  filter(!is.na(tag_id)) |>
  group_by(site, tag_id) |>
  filter(n() > 1) |>
  ungroup() |>
  arrange(site, tag_id) |>
  select(row, site, treatment, subplot, tag_id, species, dbh, Comments) |>
  print(n = Inf, width = Inf)

# Species codes used in each year
large_midstory_2025 |>
  filter(!empty) |>
  count(species, name = "trees_2025") |>
  full_join(
    large_midstory_2026 |> count(species, name = "trees_2026"),
    by = "species"
  ) |>
  arrange(species) |>
  print(n = Inf)

# Missing DBH, or outside 1.5 to 4.5 inches
large_midstory_2025 |>
  filter(!empty, is.na(dbh) | dbh < 1.5 | dbh > 4.5) |>
  arrange(dbh) |>
  select(row, site, treatment, subplot, tag_id, species, dbh, Comments) |>
  print(n = Inf, width = Inf)

# Stems that changed by more than 0.5 inches between years
large_midstory_2025 |>
  filter(!is.na(tag_id)) |>
  inner_join(
    large_midstory_2026 |>
      mutate(
        subplot = str_remove(subplot, "\\.0$"),
        tag_id = str_remove(tag, "\\.0$"),
        dbh_2026 = as.numeric(if_else(dbh %in% c("-", "."), NA, dbh))
      ) |>
      select(site, subplot, tag_id, species_2026 = species, dbh_2026),
    by = c("site", "subplot", "tag_id"),
    relationship = "many-to-many"
  ) |>
  mutate(change = dbh_2026 - dbh) |>
  filter(abs(change) > 0.5) |>
  arrange(change) |>
  select(row, site, treatment, subplot, tag_id, species, species_2026, dbh, dbh_2026, change) |>
  print(n = Inf, width = Inf)