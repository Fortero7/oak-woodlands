# Clean and combine restoration seedling data

library(tidyverse)
library(here)

source(here("scripts", "functions", "order_letters.R"))

#### 2025 ----

# Load entered data and rows added from paper
seedlings_2025 <- read_csv(
  here("data", "extracted", "restoration", "2025", "vegetation_understory_seedlings.csv"),
  col_types = cols(.default = "c"),
  name_repair = "unique_quiet"
) |>
  rename(entry_note = last_col()) |>
  mutate(row = row_number()) |>
  bind_rows(
    read_csv(
      here("data", "raw", "restoration", "2025", "additions_seedlings_2025.csv"),
      col_types = cols(.default = "c")
    )
  )

# Standardize site, treatment, subplot, and quadrat
seedlings_2025 <- seedlings_2025 |>
  mutate(
    site = str_replace(str_to_upper(str_trim(Site)), "UM$", "U"),
    treatment = if_else(str_trim(Plot) == "Control", "C", order_letters(Plot)),
    subplot = str_trim(Subplot),
    quadrat = str_trim(Quadrat)
  )

# Correct site, plot, and subplot labels
seedlings_2025 <- seedlings_2025 |>
  mutate(
    site = if_else(row %in% 2015:2050, "33M", site),
    treatment = case_when(
      row %in% 691:700 ~ "FM",
      row %in% 766:776 ~ "F",
      row %in% 846:849 ~ "H",
      row %in% 939:942 ~ "FM",
      row %in% 1001:1005 ~ "FH",
      row %in% 1137:1146 ~ "BFHM",
      row %in% 1284:1291 ~ "FM",
      row %in% 1650:1653 ~ "BFHM",
      .default = treatment
    ),
    subplot = if_else(row %in% 744:745, "4", subplot)
  )

# Mark empty quadrats and correct species codes and counts
seedlings_2025 <- seedlings_2025 |>
  mutate(
    empty = Species %in% "." | str_detect(coalesce(entry_note, ""), "no dots"),
    species = case_when(
      empty ~ NA,
      row %in% 322 ~ "sasalb",
      Species == "ace" ~ "acerub",
      Species %in% c("amaspp", "ameapp", "amearb") ~ "amespp",
      Species == "corame" ~ "hamvir",
      Species == "quemen" ~ "quemon",
      Species == "RO" ~ "querub",
      .default = Species
    ),
    count = if_else(empty, 0, as.numeric(Count))
  )

# Remove empty rows from quadrats that do have stems
seedlings_2025 <- seedlings_2025 |>
  group_by(site, treatment, subplot, quadrat) |>
  filter(!(empty & any(!empty))) |>
  ungroup()

#### 2026 ----

# Load and standardize labels
seedlings_2026 <- read_csv(
  here("data", "extracted", "restoration", "2026", "vegetation_understory_seedlings.csv"),
  col_types = cols(.default = "c")
) |>
  rename_with(\(x) str_replace_all(str_to_lower(x), " ", "_")) |>
  rename_with(\(x) paste0("count_", 1:6), starts_with("count")) |>
  mutate(
    row = row_number(),
    site = str_to_upper(str_trim(site)),
    treatment = order_letters(plot),
    subplot = str_remove(subplot, "\\.0$"),
    quadrat = str_remove(quadrat, "\\.0$")
  )

# Correct site and plot labels
seedlings_2026 <- seedlings_2026 |>
  mutate(
    site = if_else(row %in% c(67:76, 535:550), "75U", site),
    treatment = if_else(row %in% 1047:1056, "BFM", treatment)
  )

# Give each species its own row
seedlings_2026 <- seedlings_2026 |>
  select(row, site, treatment, subplot, quadrat, matches("^(species|count)_")) |>
  pivot_longer(
    matches("^(species|count)_"),
    names_to = c(".value", "entry"),
    names_pattern = "(species|count)_(\\d)"
  ) |>
  mutate(
    species = str_to_lower(str_trim(species)),
    species = if_else(species %in% c(".", "-"), NA, species),
    count = as.numeric(if_else(str_detect(count, "\\d"), count, NA))
  )

# Keep one row with a count of zero for empty quadrats
seedlings_2026 <- seedlings_2026 |>
  mutate(
    has_stems = !is.na(species) | !is.na(count),
    empty = !any(has_stems),
    .by = row
  ) |>
  filter(has_stems | (empty & entry == "1")) |>
  mutate(
    count = if_else(empty, 0, count),
    assumed_empty = FALSE
  ) |>
  select(-has_stems, -entry)

# Add 33M quadrats that were not written down because they were empty
seedlings_2026 <- seedlings_2026 |>
  bind_rows(
    expand_grid(
      site = "33M",
      treatment = unique(seedlings_2026$treatment),
      subplot = as.character(1:4),
      quadrat = as.character(1:4)
    ) |>
      anti_join(seedlings_2026, by = c("site", "treatment", "subplot", "quadrat")) |>
      mutate(count = 0, empty = TRUE, assumed_empty = TRUE)
  )

# Remove extra species entries that are not on paper
seedlings_2026 <- seedlings_2026 |>
  mutate(copy = row_number(), .by = c(row, species)) |>
  filter(
    !(row %in% 711 & species %in% "sasalb" & copy == 2),
    !(row %in% 1020 & species %in% "quemon" & copy == 2)
  )

# Correct species and counts from paper
seedlings_2026 <- seedlings_2026 |>
  mutate(
    species = if_else(species %in% "misc", "unknown", species),
    count = case_when(
      row == 273 & species == "acerub" ~ 2,
      row == 321 & species == "sasalb" ~ 5,
      .default = count
    )
  )

# Add together counts for species listed twice in a quadrat
seedlings_2026 <- seedlings_2026 |>
  mutate(count = sum(count), .by = c(site, treatment, subplot, quadrat, species)) |>
  distinct(site, treatment, subplot, quadrat, species, .keep_all = TRUE) |>
  select(-copy)