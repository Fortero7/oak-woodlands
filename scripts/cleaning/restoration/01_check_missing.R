# Check restoration data for missing plots and mislabeled tags
# Some of these checks happen in the check scripts for each data type, particularly 2026 and onward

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

#### Overstory ----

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

# Standardize 2026 site and treatment
overstory_2026 <- overstory_2026 |>
  mutate(
    site = str_to_upper(str_trim(site)) |>
      str_remove("^0+") |>
      str_replace("UM$", "U"),
    treatment = if_else(str_trim(plot) == "Control", "C", order_letters(plot))
  )

# 2026 entries that don't match any plot in the design
overstory_2026 |>
  anti_join(expected, by = c("site", "treatment")) |>
  count(site, plot)

# 2026 plots with no overstory data
expected |>
  anti_join(overstory_2026, by = c("site", "treatment"))

# 2026 trees per plot
overstory_2026 |>
  count(site, treatment) |>
  pivot_wider(names_from = site, values_from = n) |>
  print(n = Inf)

# 2026 rows with no species or DBH entered
overstory_2026 |>
  filter(is.na(species) | is.na(dbh)) |>
  count(site, treatment, name = "blank_rows") |>
  print(n = Inf)

# Anything in the unnamed column
overstory_2026 |>
  filter(!is.na(`...7`)) |>
  select(site, plot, tag, species, dbh, comments, `...7`) |>
  print(n = Inf, width = Inf)

#### Large Midstory ----

# Load 2025 large midstory
large_midstory_2025 <- read_csv(
  here("data", "extracted", "restoration", "2025", "vegetation_large_midstory.csv"),
  col_types = cols(.default = "c")
)

# See how it was entered
glimpse(large_midstory_2025)

# Standardize site, treatment, and subplot
large_midstory_2025 <- large_midstory_2025 |>
  mutate(
    site = str_to_upper(str_trim(Site)),
    treatment = order_letters(Plot),
    subplot = str_trim(Subplot)
  )

# Entries that don't match any plot in the design
large_midstory_2025 |>
  anti_join(expected, by = c("site", "treatment")) |>
  count(Site, Plot)

# Subplots with data in each plot
expected |>
  left_join(large_midstory_2025, by = c("site", "treatment")) |>
  group_by(site, treatment) |>
  summarise(
    subplots = paste(sort(unique(subplot)), collapse = ","),
    .groups = "drop"
  ) |>
  pivot_wider(names_from = site, values_from = subplots) |>
  print(n = Inf)

# Stems per plot
large_midstory_2025 |>
  count(site, treatment) |>
  pivot_wider(names_from = site, values_from = n) |>
  print(n = Inf)

# Load 2026 large midstory
large_midstory_2026 <- read_csv(
  here("data", "extracted", "restoration", "2026", "vegetation_large_midstory.csv"),
  col_types = cols(.default = "c")
) |>
  rename_with(str_to_lower)

# Tags with a different plot or subplot in each year
large_midstory_2025 |>
  mutate(tag = as.numeric(Tag)) |>
  filter(!is.na(tag)) |>
  select(site, tag, plot_2025 = treatment, subplot_2025 = subplot) |>
  inner_join(
    large_midstory_2026 |>
      mutate(
        site = str_to_upper(str_trim(site)),
        tag = as.numeric(tag),
        plot_2026 = order_letters(plot),
        subplot_2026 = str_remove(subplot, "\\.0$")
      ) |>
      filter(!is.na(tag)) |>
      select(site, tag, plot_2026, subplot_2026),
    by = c("site", "tag"),
    relationship = "many-to-many"
  ) |>
  filter(plot_2025 != plot_2026 | subplot_2025 != subplot_2026) |>
  group_by(site, plot_2025, subplot_2025, plot_2026, subplot_2026) |>
  summarise(
    trees = n(),
    lowest_tag = min(tag),
    highest_tag = max(tag),
    .groups = "drop"
  ) |>
  print(n = Inf)

#### Small Midstory ----

# Load 2025 small midstory
small_midstory_2025 <- read_csv(
  here("data", "extracted", "restoration", "2025", "vegetation_small_midstory.csv"),
  col_types = cols(.default = "c")
)

# See how it was entered
glimpse(small_midstory_2025)

# Standardize site, treatment, transect, and size class
small_midstory_2025 <- small_midstory_2025 |>
  mutate(
    site = str_to_upper(str_trim(Site)),
    treatment = order_letters(Plot),
    transect = str_trim(Transect),
    size_class = str_trim(`Size class`)
  )

# Entries that don't match any plot in the design
small_midstory_2025 |>
  anti_join(expected, by = c("site", "treatment")) |>
  count(Site, Plot)

# Transects with data in each plot
expected |>
  left_join(small_midstory_2025, by = c("site", "treatment")) |>
  group_by(site, treatment) |>
  summarise(
    transects = paste(sort(unique(transect)), collapse = ","),
    .groups = "drop"
  ) |>
  pivot_wider(names_from = site, values_from = transects) |>
  print(n = Inf)

# Transects without exactly size classes 1 and 2
small_midstory_2025 |>
  group_by(site, treatment, transect) |>
  summarise(
    size_classes = paste(sort(unique(size_class)), collapse = ","),
    .groups = "drop"
  ) |>
  filter(size_classes != "1,2") |>
  print(n = Inf)

#### Seedlings ----

# Load 2025 seedlings
seedlings_2025 <- read_csv(
  here("data", "extracted", "restoration", "2025", "vegetation_understory_seedlings.csv"),
  col_types = cols(.default = "c")
)

# See how it was entered
glimpse(seedlings_2025)

# Standardize site, treatment, subplot, and quadrat
seedlings_2025 <- seedlings_2025 |>
  mutate(
    site = str_to_upper(str_trim(Site)),
    treatment = order_letters(Plot),
    subplot = str_trim(Subplot),
    quadrat = str_trim(Quadrat)
  )

# Entries that don't match a plot, subplot, or quadrat in the design
seedlings_2025 |>
  mutate(row = row_number()) |>
  anti_join(
    expected |> expand_grid(subplot = as.character(1:4), quadrat = as.character(1:4)),
    by = c("site", "treatment", "subplot", "quadrat")
  ) |>
  select(row, Site, Plot, Subplot, Quadrat, Species, Count, Comments, Date, Crew) |>
  print(n = Inf, width = Inf)

# Quadrats recorded in each plot, out of 16
expected |>
  left_join(
    seedlings_2025 |> distinct(site, treatment, subplot, quadrat),
    by = c("site", "treatment")
  ) |>
  group_by(site, treatment) |>
  summarise(quadrats = sum(!is.na(quadrat)), .groups = "drop") |>
  pivot_wider(names_from = site, values_from = quadrats) |>
  print(n = Inf)

# Missing quadrats in each subplot
expected |>
  expand_grid(subplot = as.character(1:4), quadrat = as.character(1:4)) |>
  anti_join(seedlings_2025, by = c("site", "treatment", "subplot", "quadrat")) |>
  group_by(site, treatment, subplot) |>
  summarise(missing = paste(quadrat, collapse = ","), .groups = "drop") |>
  print(n = Inf)

# Anything in the unnamed column
seedlings_2025 |>
  filter(!is.na(`...11`)) |>
  select(Site, Plot, Subplot, Quadrat, Species, Count, Comments, `...11`) |>
  print(n = Inf, width = Inf)

#### Understory Cover ----

# Load 2025 understory cover
cover_2025 <- read_csv(
  here("data", "extracted", "restoration", "2025", "vegetation_understory_cover.csv"),
  col_types = cols(.default = "c")
)

# See how it was entered
glimpse(cover_2025)

# Standardize site, treatment, subplot, and quadrat
cover_2025 <- cover_2025 |>
  mutate(
    row = row_number(),
    site = str_to_upper(str_trim(Site)) |>
      str_remove("^0+") |>
      str_replace("UM$", "U"),
    treatment = if_else(str_trim(Plot) == "Control", "C", order_letters(Plot)),
    subplot = str_trim(Subplot),
    quadrat = str_trim(Quadrat)
  )

# Labels that don't match a plot, subplot, or quadrat in the design
cover_2025 |>
  anti_join(
    expected |> expand_grid(subplot = as.character(1:4), quadrat = as.character(1:4)),
    by = c("site", "treatment", "subplot", "quadrat")
  ) |>
  count(Site, Plot, Subplot, Quadrat) |>
  print(n = Inf)

# Missing quadrats in each subplot
expected |>
  expand_grid(subplot = as.character(1:4), quadrat = as.character(1:4)) |>
  anti_join(cover_2025, by = c("site", "treatment", "subplot", "quadrat")) |>
  group_by(site, treatment, subplot) |>
  summarise(missing = paste(quadrat, collapse = ","), .groups = "drop") |>
  print(n = Inf)


#### Duff Depth ----

# Load 2025 duff depth
duff_depth_2025 <- read_csv(
  here("data", "extracted", "restoration", "2025", "vegetation_duff_depth.csv"),
  col_types = cols(.default = "c")
)

# See how it was entered
glimpse(duff_depth_2025)
