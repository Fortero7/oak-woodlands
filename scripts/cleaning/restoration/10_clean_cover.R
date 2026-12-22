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