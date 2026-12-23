# Clean and combine restoration duff depth data

library(tidyverse)
library(here)

source(here("scripts", "functions", "order_letters.R"))

#### 2025 ----

# Load and standardize site, treatment, quadrant, and depth
duff_depth_2025 <- read_csv(
  here("data", "extracted", "restoration", "2025", "vegetation_duff_depth.csv"),
  col_types = cols(.default = "c")
) |>
  mutate(
    row = row_number(),
    site = str_to_upper(str_trim(Site)) |>
      str_remove("^0+") |>
      str_replace("UM$", "U"),
    treatment = if_else(str_trim(Plot) == "Control", "C", order_letters(Plot)),
    quadrant = str_trim(Quadrant),
    depth = as.numeric(Depth)
  )

#### 2026 ----

# Load 2026 and add plots entered from paper
duff_depth_2026 <- bind_rows(
  read_csv(
    here("data", "extracted", "restoration", "2026", "vegetation_duff_depth.csv"),
    col_types = cols(.default = "c")
  ) |>
    rename_with(str_to_lower),
  read_csv(
    here("data", "raw", "restoration", "2026", "additions_duff_depth_2026.csv"),
    col_types = cols(.default = "c")
  ) |>
    filter(!is.na(depth))
)

# Standardize labels and convert depth to a number
duff_depth_2026 <- duff_depth_2026 |>
  mutate(
    site = str_to_upper(str_trim(site)),
    treatment = order_letters(plot),
    quadrant = str_remove(quadrant, "\\.0$"),
    depth = as.numeric(if_else(depth %in% c(".", "-"), NA, depth))
  )