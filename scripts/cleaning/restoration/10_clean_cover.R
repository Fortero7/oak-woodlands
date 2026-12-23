# Clean and combine restoration understory cover data

library(tidyverse)
library(here)

source(here("scripts", "functions", "order_letters.R"))

#### 2025 ----

# Load and standardize site, treatment, subplot, and quadrat
cover_2025 <- read_csv(
  here("data", "extracted", "restoration", "2025", "vegetation_understory_cover.csv"),
  col_types = cols(.default = "c")
) |>
  mutate(
    row = row_number(),
    site = str_to_upper(str_trim(Site)) |>
      str_remove("^0+") |>
      str_replace("UM$", "U"),
    treatment = if_else(str_trim(Plot) == "Control", "C", order_letters(Plot)),
    subplot = str_trim(Subplot),
    quadrat = str_trim(Quadrat)
  )

# Correct site, plot, and subplot labels
cover_2025 <- cover_2025 |>
  mutate(
    site = case_when(
      row %in% 283:290 ~ "100M",
      row %in% 337:360 ~ "100U",
      row %in% 1149:1212 ~ "33M",
      row %in% 1417:1432 ~ "75M",
      .default = site
    ),
    treatment = case_when(
      row %in% 17:24 ~ "H",
      row %in% 427:434 ~ "F",
      row %in% 689:696 ~ "BFHM",
      row %in% 1157:1164 ~ "BF",
      row == 1229 ~ "F",
      .default = treatment
    ),
    subplot = if_else(row %in% 483:484, "4", subplot)
  )

# Convert cover to numbers, with dashes as zero
cover_2025 <- cover_2025 |>
  mutate(across(Trees:Litter, \(x) as.numeric(if_else(x == "-", "0", x))))

# Correct litter values and estimate one missing tree cover
# 1% is the median tree cover for quadrats with one seedling
cover_2025 <- cover_2025 |>
  mutate(
    Litter = case_when(
      row == 569 ~ 75,
      row == 942 ~ 50,
      row == 1015 ~ 95,
      .default = Litter
    ),
    Trees = if_else(row == 808, 1, Trees),
    cover_note = case_when(
      row == 569 ~ "Litter hard to read on paper, best reading",
      row == 808 ~ "Tree cover estimated from one seedling",
      .default = NA
    )
  )

#### 2026 ----

# Load and standardize labels
cover_2026 <- read_csv(
  here("data", "extracted", "restoration", "2026", "vegetation_understory_cover.csv"),
  col_types = cols(.default = "c")
) |>
  rename_with(\(x) str_replace_all(str_to_lower(x), " ", "_")) |>
  mutate(
    row = row_number(),
    site = str_to_upper(str_trim(site)),
    treatment = order_letters(plot),
    subplot = str_remove(subplot, "\\.0$"),
    quadrat = str_remove(quadrat, "\\.0$")
  )

# Remove quadrats that were not sampled
cover_2026 <- cover_2026 |>
  filter(!row %in% c(79:82, 645:660))

# Correct plot and quadrat labels
cover_2026 <- cover_2026 |>
  mutate(
    treatment = case_when(
      row %in% 187:202 ~ "FHM",
      row %in% 661:676 ~ "F",
      row %in% 1145:1160 ~ "BF",
      .default = treatment
    ),
    quadrat = case_when(
      row %in% c(155, 819) ~ "3",
      row == 156 ~ "4",
      .default = quadrat
    ),
    cover_note = if_else(row %in% 661:676, "Plot inferred, entered as 100M C", NA)
  )

# Convert cover to numbers
cover_2026 <- cover_2026 |>
  mutate(across(trees:litter, as.numeric))