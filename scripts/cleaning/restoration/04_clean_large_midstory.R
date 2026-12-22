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