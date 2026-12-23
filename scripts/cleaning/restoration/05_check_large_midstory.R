# Check cleaned restoration large midstory data for tree-level errors

library(tidyverse)
library(here)

source(here("scripts", "cleaning", "restoration", "04_clean_large_midstory.R"))

# Combine years for checking
large_midstory_check <- bind_rows(
  `2025` = large_midstory_2025 |>
    select(site, treatment, subplot, tag_id, species, dbh, empty, comments = Comments),
  `2026` = large_midstory_2026 |>
    select(site, treatment, subplot, tag_id, species, dbh, empty, comments, entry_note),
  .id = "year"
)

# Subplots recorded in 2026
large_midstory_check |>
  filter(year == "2026") |>
  summarise(
    subplots = paste(sort(unique(subplot)), collapse = ","),
    .by = c(site, treatment)
  ) |>
  pivot_wider(names_from = site, values_from = subplots) |>
  arrange(treatment) |>
  print(n = Inf)

# Tags used more than once at a site in the same year
large_midstory_check |>
  filter(!is.na(tag_id)) |>
  filter(n() > 1, .by = c(year, site, tag_id)) |>
  arrange(year, site, tag_id) |>
  print(n = Inf, width = Inf)

# Species codes used in each year
large_midstory_check |>
  filter(!empty) |>
  count(year, species) |>
  pivot_wider(names_from = year, values_from = n) |>
  arrange(species) |>
  print(n = Inf)

# Missing DBH, or outside 1.5 to 4.5 inches
large_midstory_check |>
  filter(!empty, is.na(dbh) | dbh < 1.5 | dbh > 4.5) |>
  arrange(year, site, treatment, subplot) |>
  print(n = Inf, width = Inf)

# 2025 trees with no match in 2026
large_midstory_check |>
  filter(year == "2025", !is.na(tag_id)) |>
  anti_join(
    large_midstory_check |> filter(year == "2026"),
    by = c("site", "tag_id")
  ) |>
  print(n = Inf, width = Inf)

# Match trees between years
large_midstory_matched <- inner_join(
  large_midstory_check |>
    filter(year == "2025", !is.na(tag_id)) |>
    select(site, tag_id, treatment, subplot, species, dbh),
  large_midstory_check |>
    filter(year == "2026", !is.na(tag_id)) |>
    select(site, tag_id, treatment, subplot, species, dbh, comments),
  by = c("site", "tag_id"),
  suffix = c("_2025", "_2026")
)

# Trees with a different plot, subplot, or species in each year
large_midstory_matched |>
  filter(
    treatment_2025 != treatment_2026 |
      subplot_2025 != subplot_2026 |
      species_2025 != species_2026
  ) |>
  print(n = Inf, width = Inf)

# Trees that changed by more than 0.5 inches between years
large_midstory_matched |>
  mutate(change = dbh_2026 - dbh_2025) |>
  filter(abs(change) > 0.5) |>
  arrange(change) |>
  select(
    site, treatment_2026, subplot_2026, tag_id, species_2026,
    dbh_2025, dbh_2026, change, comments
  ) |>
  print(n = Inf, width = Inf)

# Plots where most trees have the same DBH in both years
large_midstory_matched |>
  filter(!is.na(dbh_2025), !is.na(dbh_2026)) |>
  summarise(
    trees = n(),
    same_dbh = sum(near(dbh_2025, dbh_2026)),
    .by = c(site, treatment_2026)
  ) |>
  filter(trees >= 3, same_dbh / trees > 0.5) |>
  arrange(desc(same_dbh / trees)) |>
  print(n = Inf)

# 33U B subplot 1 in both years
large_midstory_matched |>
  filter(site == "33U", treatment_2026 == "B", subplot_2026 == "1") |>
  select(tag_id, species_2026, dbh_2025, dbh_2026)