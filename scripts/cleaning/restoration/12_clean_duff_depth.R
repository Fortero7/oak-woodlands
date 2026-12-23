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