# Clean and combine restoration overstory data

library(tidyverse)
library(here)

source(here("scripts", "functions", "order_letters.R"))

# Plot corrections by tag range, documented in the Data Cleaning Log
corrections_2025 <- tribble(
  ~site,  ~first_tag, ~last_tag, ~corrected,
  "33M",         196,       205, "H",
  "33M",         235,       242, "BH",
  "75M",         686,       707, "BH",
  "75M",         708,       727, "BFH",
  "75M",         805,       811, "BM",
  "75M",         812,       822, "BFM",
  "75M",         883,       892, "M",
  "75U",        1322,      1322, "BFM",
  "100M",       2185,      2192, "H",
  "100M",       2228,      2237, "FHM"
)

# Load 2025 and correct the plots of tagged trees
overstory_2025 <- read_csv(
  here("data", "extracted", "restoration", "2025", "vegetation_overstory.csv"),
  col_types = cols(.default = "c")
) |>
  mutate(
    row = row_number(),
    site = str_to_upper(str_trim(Site)),
    entered = order_letters(Plot),
    tag = as.numeric(na_if(Tag, "."))
  ) |>
  left_join(
    corrections_2025,
    by = join_by(site, between(tag, first_tag, last_tag))
  ) |>
  mutate(treatment = if_else(is.na(tag), NA, coalesce(corrected, entered)))

# Give untagged trees the plot of the tagged trees around them
overstory_2025 <- overstory_2025 |>
  mutate(above = treatment, below = treatment) |>
  group_by(site, entered) |>
  fill(above, .direction = "down") |>
  fill(below, .direction = "up") |>
  ungroup() |>
  mutate(treatment = coalesce(treatment, above, below, entered))