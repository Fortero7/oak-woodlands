# Clean and combine restoration small midstory data

library(tidyverse)
library(here)

source(here("scripts", "functions", "order_letters.R"))

#### 2025 ----

# Load and standardize site, treatment, transect, and size class
small_midstory_2025 <- read_csv(
  here("data", "extracted", "restoration", "2025", "vegetation_small_midstory.csv"),
  col_types = cols(.default = "c")
) |>
  mutate(
    row = row_number(),
    site = str_to_upper(str_trim(Site)),
    treatment = order_letters(Plot),
    transect = str_trim(Transect),
    size_class = str_trim(`Size class`)
  )

# Correct site and plot labels
small_midstory_2025 <- small_midstory_2025 |>
  mutate(
    treatment = case_when(
      site == "100U" & Plot == "???" ~ "FM",
      site == "100U" & row %in% 344:349 ~ "B",
      site == "75M" & row %in% 526:529 ~ "HM",
      .default = treatment
    ),
    site = if_else(row %in% 677:693, "33M", site)
  )

# Mark empty size classes and convert counts
small_midstory_2025 <- small_midstory_2025 |>
  mutate(
    empty = Species %in% "-",
    species = if_else(empty, NA, Species),
    count = as.numeric(Count)
  )

# Remove empty rows from size classes that do have stems
small_midstory_2025 <- small_midstory_2025 |>
  group_by(site, treatment, transect, size_class) |>
  filter(!(empty & any(!empty))) |>
  ungroup()

# Correct counts and species codes
small_midstory_2025 <- small_midstory_2025 |>
  mutate(
    count = case_when(
      row == 277 ~ 31,
      row == 319 ~ 5,
      row == 411 ~ 9,
      row == 781 ~ 6,
      row == 782 ~ 3,
      .default = count
    ),
    species = case_when(
      row %in% 781:782 ~ "unknown",
      species == "ame" ~ "amespp",
      species %in% c("corame", "hambir", "hamver") ~ "hamvir",
      species == "pinalb" ~ "pinstr",
      species == "betapp" ~ "betpap",
      species == "vacmem" ~ "vacspp",
      .default = species
    )
  ) |>
  filter(row != 242)

# Add together counts for species that were merged
small_midstory_2025 <- small_midstory_2025 |>
  mutate(
    count = sum(count),
    .by = c(site, treatment, transect, size_class, species)
  ) |>
  distinct(site, treatment, transect, size_class, species, .keep_all = TRUE)

#### 2026 ----

# Load 2026, drop blank rows, and fill in labels that were only typed once
small_midstory_2026 <- read_csv(
  here("data", "extracted", "restoration", "2026", "vegetation_small_midstory.csv"),
  col_types = cols(.default = "c")
) |>
  rename_with(\(x) str_replace_all(str_to_lower(x), " ", "_")) |>
  mutate(
    row = row_number(),
    site = str_to_upper(str_trim(site)),
    treatment = na_if(order_letters(plot), ""),
    transect = str_remove(transect, "\\.0$"),
    size_class = str_remove(size_class, "\\.0$")
  ) |>
  filter(if_any(matches("^(species|count)_"), \(x) !is.na(x))) |>
  fill(site, treatment, transect)

# Give each species its own row
small_midstory_2026 <- small_midstory_2026 |>
  select(row, site, treatment, transect, size_class, matches("^(species|count)_"), comments) |>
  pivot_longer(
    matches("^(species|count)_"),
    names_to = c(".value", "entry"),
    names_pattern = "(species|count)_(\\d)"
  ) |>
  mutate(
    species = if_else(species %in% c(".", "-"), NA, species),
    count = as.numeric(if_else(str_detect(count, "\\d"), count, NA))
  )

# Correct species codes
small_midstory_2026 <- small_midstory_2026 |>
  mutate(species = if_else(species %in% "amearb", "amespp", species))

# Remove species that were written down with no tally
small_midstory_2026 <- small_midstory_2026 |>
  filter(
    !(row == 265 & species %in% "kallat"),
    !(row == 721 & species %in% "sasalb"),
    !(row == 722 & species %in% "kallat")
  )

# Keep one row with a count of zero where nothing was found
small_midstory_2026 <- small_midstory_2026 |>
  mutate(
    has_stems = !is.na(species) | !is.na(count),
    empty = !any(has_stems),
    .by = row
  ) |>
  filter(has_stems | (empty & entry == "1")) |>
  mutate(
    count = if_else(empty, 0, count),
    assumed_empty = str_detect(coalesce(comments, ""), "not written down")
  ) |>
  select(-has_stems, -entry)