# Check restoration data for missing plots and mislabeled tags

library(tidyverse)
library(here)

# Build the expected plots: 6 sites x 16 treatment combinations
expected <- expand_grid(
  site = c("33M", "33U", "75M", "75U", "100M", "100U"),
  burn = c("", "B"),
  fence = c("", "F"),
  herbicide = c("", "H"),
  mastication = c("", "M")
) |>
  mutate(
    treatment = paste0(burn, fence, herbicide, mastication),
    treatment = if_else(treatment == "", "C", treatment)
  ) |>
  select(site, treatment)

# Load 2025 overstory
overstory_2025 <- read_csv(
  here("data", "extracted", "restoration", "2025", "vegetation_overstory.csv"),
  col_types = cols(.default = "c")
)

# See how it was entered
glimpse(overstory_2025)

# Put treatment letters in alphabetical order (FMHB becomes BFHM)
source(here("scripts", "functions", "order_letters.R"))

overstory_2025 <- overstory_2025 |>
  mutate(
    site = str_to_upper(str_trim(Site)),
    treatment = order_letters(Plot)
  )

# Entries that don't match any plot in the design
overstory_2025 |>
  anti_join(expected, by = c("site", "treatment")) |>
  count(Site, Plot)

# Plots in the design with no overstory data
expected |>
  anti_join(overstory_2025, by = c("site", "treatment"))

# Trees per plot
overstory_2025 |>
  count(site, treatment) |>
  pivot_wider(names_from = site, values_from = n) |>
  print(n = Inf)

# Load 2026 overstory
overstory_2026 <- read_csv(
  here("data", "extracted", "restoration", "2026", "vegetation_overstory.csv"),
  col_types = cols(.default = "c")
) |>
  rename_with(str_to_lower)

# Keep one row per tag with a standardized plot code
tags_2025 <- overstory_2025 |>
  mutate(tag = as.numeric(na_if(Tag, "."))) |>
  filter(!is.na(tag)) |>
  distinct(site, tag, plot_2025 = treatment)

tags_2026 <- overstory_2026 |>
  mutate(
    site = str_to_upper(str_trim(site)),
    tag = as.numeric(na_if(tag, ".")),
    plot_2026 = order_letters(plot)
  ) |>
  filter(!is.na(tag)) |>
  distinct(site, tag, plot_2026)

# Tags with a different plot in each year
tags_2025 |>
  inner_join(tags_2026, by = c("site", "tag"), relationship = "many-to-many") |>
  filter(plot_2025 != plot_2026) |>
  group_by(site, plot_2025, plot_2026) |>
  summarise(
    trees = n(),
    lowest_tag = min(tag),
    highest_tag = max(tag),
    .groups = "drop"
  ) |>
  print(n = Inf)