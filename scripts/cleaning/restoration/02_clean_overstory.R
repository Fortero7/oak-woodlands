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

# Correct tags and species codes
overstory_2025 <- overstory_2025 |>
  mutate(
    tag_id = case_when(
      Tag == "1405A" ~ "3100",
      Tag == "1405B" ~ "1405",
      Tag == "." ~ NA,
      .default = Tag
    ),
    species = case_when(
      Species == "betpap" & !is.na(tag) & !tag %in% c(1394, 1395) ~ "betpop",
      Species == "casame" ~ "casden",
      Species == "pinalb" ~ "pinstr",
      Species == "quea" ~ "quealb",
      Species == "queem" ~ "quemon",
      Species %in% c("unk", "unkown") ~ "unknown",
      site == "75U" & Tag == "1538" ~ "quemon",
      .default = Species
    ),
    dbh = as.numeric(DBH)
  )

# Remove the double entry of tag 1781 and the empty row for tag 1000
overstory_2025 <- overstory_2025 |>
  filter(
    !(site == "100U" & Tag %in% "1781" & near(dbh, 8.7)),
    !(site == "75U" & Tag %in% "1000")
  )

# Correct DBH typos and swapped tags
overstory_2025 <- overstory_2025 |>
  mutate(
    dbh = case_when(
      site == "33U" & tag_id == "2496" ~ 9.0,
      site == "33U" & tag_id == "374" ~ NA,
      site == "33U" & tag_id == "375" ~ 5.4,
      site == "75M" & tag_id == "804" ~ 12.5,
      site == "75U" & tag_id == "987" ~ 24.8,
      site == "75U" & tag_id == "988" ~ 8.5,
      site == "100U" & tag_id == "1908" ~ 11.9,
      site == "100U" & tag_id == "1910" ~ 10.2,
      site == "75U" & tag_id == "1184" ~ 8.6,
      site == "33U" & tag_id == "2563" ~ 6.6,
      site == "100U" & tag_id == "2134" ~ 5.8,
      .default = dbh
    ),
    species = case_when(
      site == "75U" & tag_id == "987" ~ "querub",
      site == "75U" & tag_id == "988" ~ "acerub",
      .default = species
    )
  )

# Remove a tree below the 4.5 inch overstory minimum
overstory_2025 <- overstory_2025 |>
  filter(!(site == "33M" & tag_id %in% "197"))