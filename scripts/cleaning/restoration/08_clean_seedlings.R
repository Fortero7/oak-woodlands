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