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

# Correct plot labels and transect numbers
small_midstory_2025 <- small_midstory_2025 |>
  mutate(
    treatment = case_when(
      site == "100U" & Plot == "???" ~ "FM",
      site == "100U" & row %in% 344:349 ~ "B",
      site == "75M" & row %in% 526:529 ~ "HM",
      .default = treatment
    ),
    transect = case_when(
      site == "33U" & row %in% c(38:39, 53:56) ~ "3",
      site == "33U" & row %in% 57:58 ~ "4",
      .default = transect
    )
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