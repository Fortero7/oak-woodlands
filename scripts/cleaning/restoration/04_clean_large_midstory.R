# Clean and combine restoration large midstory data

library(tidyverse)
library(here)

source(here("scripts", "functions", "order_letters.R"))

#### 2025 ----

# Load and standardize site, treatment, and subplot
large_midstory_2025 <- read_csv(
  here("data", "extracted", "restoration", "2025", "vegetation_large_midstory.csv"),
  col_types = cols(.default = "c")
) |>
  mutate(
    row = row_number(),
    site = str_to_upper(str_trim(Site)),
    treatment = order_letters(Plot),
    subplot = str_trim(Subplot)
  )

# Correct subplot numbers
large_midstory_2025 <- large_midstory_2025 |>
  mutate(
    subplot = case_when(
      site == "33U" & treatment == "B" & subplot %in% c("4", "5", "6") ~ "3",
      site == "33U" & treatment == "FM" & row == 425 ~ "3",
      .default = subplot
    )
  )

# Mark empty subplots and convert values
large_midstory_2025 <- large_midstory_2025 |>
  mutate(
    empty = Species %in% "-",
    tag_id = if_else(Tag %in% c("-", "."), NA, Tag),
    species = if_else(empty, NA, Species),
    dbh = as.numeric(if_else(DBH %in% c("-", "."), NA, DBH))
  )

# Correct tags, species codes, and DBH
large_midstory_2025 <- large_midstory_2025 |>
  mutate(
    tag_id = case_when(
      site == "33M" & tag_id == "7071A" ~ "7071",
      site == "33M" & tag_id == "7072B" ~ "7072",
      site == "75U" & tag_id == "7221" & near(dbh, 2.5) ~ "7222",
      .default = tag_id
    ),
    species = case_when(
      site == "75U" & tag_id == "7158" ~ "acerub",
      species %in% c("corame", "hamver") ~ "hamvir",
      species == "quem" ~ "quemon",
      .default = species
    ),
    dbh = if_else(site == "100U" & tag_id %in% "7281", 4.0, dbh)
  )

#### 2026 ----

# Load and standardize site, treatment, subplot, and tag
large_midstory_2026 <- read_csv(
  here("data", "extracted", "restoration", "2026", "vegetation_large_midstory.csv"),
  col_types = cols(.default = "c")
) |>
  rename_with(str_to_lower) |>
  mutate(
    row = row_number(),
    site = str_to_upper(str_trim(site)),
    treatment = order_letters(plot),
    subplot = str_remove(subplot, "\\.0$"),
    tag_id = str_extract(tag, "\\d+"),
    species = if_else(species %in% c("-", "."), NA, species)
  )

# Remove rows entered twice, a tree now in the overstory, and a plot with no sheet
large_midstory_2026 <- large_midstory_2026 |>
  filter(
    !row %in% 261:271,
    !(site == "75U" & tag_id %in% "7128" & species %in% "hamvir"),
    !(site == "33M" & tag_id %in% "7023"),
    !(site == "100M" & treatment == "F")
  )

# Load trees entered from paper, except 7235, which was already entered as 7418
additions_2026 <- read_csv(
  here("data", "raw", "restoration", "2026", "additions_large_midstory_2026.csv"),
  col_types = cols(.default = "c")
) |>
  filter(str_detect(tag, "\\d"), tag != "7235") |>
  mutate(treatment = order_letters(plot)) |>
  select(
    site, treatment, subplot,
    tag_id = tag, species_added = species, dbh_added = dbh, entry_note = comments
  )

# Fill in trees that had no DBH, then add trees that were never entered
large_midstory_2026 <- large_midstory_2026 |>
  left_join(
    additions_2026,
    by = c("site", "treatment", "subplot", "tag_id"),
    relationship = "many-to-one"
  ) |>
  mutate(
    species = coalesce(species_added, species),
    dbh = coalesce(dbh_added, dbh)
  ) |>
  select(-species_added, -dbh_added) |>
  bind_rows(
    additions_2026 |>
      anti_join(
        large_midstory_2026,
        by = c("site", "treatment", "subplot", "tag_id")
      ) |>
      rename(species = species_added, dbh = dbh_added)
  )

# Correct tags, species codes, and DBH
large_midstory_2026 <- large_midstory_2026 |>
  mutate(
    tag_id = if_else(
      site == "75U" & treatment == "B" & subplot == "3" & tag_id %in% "7121",
      "7421",
      tag_id
    ),
    species = case_when(
      species == "quelil" ~ "queili",
      species == "uknwn" ~ "unknown",
      .default = species
    ),
    dbh = as.numeric(if_else(str_detect(dbh, "\\d"), dbh, NA)),
    dbh = case_when(
      site == "33U" & tag_id == "7317" ~ 3.6,
      site == "33U" & tag_id == "7318" ~ 1.7,
      site == "33U" & tag_id == "7320" ~ 3.5,
      site == "33U" & tag_id == "7321" ~ 1.6,
      .default = dbh
    )
  )

# Add subplots that were empty but never entered
large_midstory_2026 <- large_midstory_2026 |>
  bind_rows(
    tribble(
      ~site, ~treatment, ~subplot,
      "33U", "BH", "4",
      "33U", "C", "4",
      "33U", "FH", "4",
      "100U", "BH", "4"
    )
  )

# Mark empty subplots, and drop blank rows from subplots that have trees
large_midstory_2026 <- large_midstory_2026 |>
  mutate(empty = is.na(species) & is.na(tag_id)) |>
  filter(!(empty & any(!empty)), .by = c(site, treatment, subplot))

#### Both Years ----

# Give retagged trees their new number in 2025
large_midstory_2025 <- large_midstory_2025 |>
  mutate(
    tag_id = case_when(
      site == "33U" & tag_id == "7309" ~ "7552",
      site == "33U" & tag_id == "1109" ~ "7109",
      site == "75U" & treatment == "B" & subplot == "3" & tag_id == "7121" ~ "7421",
      site == "100U" & tag_id == "7235" ~ "7418",
      .default = tag_id
    )
  )

# Use the 2026 species and subplot where they changed
large_midstory_2025 <- large_midstory_2025 |>
  mutate(
    species = case_when(
      site == "33M" & tag_id == "7084" ~ "kallat",
      site == "75U" & tag_id == "7116" ~ "amespp",
      site == "75U" & tag_id == "7128" ~ "kallat",
      site == "75U" & tag_id == "7171" ~ "quemon",
      .default = species
    ),
    subplot = if_else(site == "33U" & tag_id %in% "7109", "2", subplot)
  )