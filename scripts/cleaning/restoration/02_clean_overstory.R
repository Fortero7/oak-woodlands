# Clean and combine restoration overstory data

library(tidyverse)
library(here)

source(here("scripts", "functions", "order_letters.R"))

#### 2025 ----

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

# Load and correct the site of tags 1673 to 1706
overstory_2025 <- read_csv(
  here("data", "extracted", "restoration", "2025", "vegetation_overstory.csv"),
  col_types = cols(.default = "c")
) |>
  mutate(
    row = row_number(),
    site_entered = str_to_upper(str_trim(Site)),
    entered = order_letters(Plot),
    tag = suppressWarnings(as.numeric(na_if(Tag, "."))),
    site = if_else(
      site_entered == "75U" & between(tag, 1673, 1706), "100U", site_entered
    )
  ) |>
  group_by(site_entered, entered) |>
  fill(site, .direction = "downup") |>
  ungroup() |>
  mutate(site = coalesce(site, site_entered))

# Correct the plots of tagged trees
overstory_2025 <- overstory_2025 |>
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
      site == "33U" & Tag == "510" ~ "3005",
      site == "33U" & Tag == "511" ~ "3006",
      site == "33U" & Tag == "2342" ~ "3012",
      site == "75M" & Tag == "643" ~ "648",
      site == "75M" & Tag == "644" ~ "643",
      site == "75M" & Tag == "645" ~ "644",
      site == "75M" & Tag == "646" ~ "645",
      site == "75M" & Tag == "647" ~ "646",
      site == "75M" & Tag == "648" ~ "647",
      site == "100U" & Tag == "1726" ~ "1727",
      site == "100U" & Tag == "1727" ~ "1728",
      site == "100U" & Tag == "1728" ~ "3023",
      site == "100U" & Tag == "1905" ~ "1909",
      site == "100U" & Tag == "1909" ~ "1905",
      site == "100U" & Tag == "2185" ~ "3009",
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
      site == "33U" & tag_id == "374" ~ NA,
      site == "33U" & tag_id == "375" ~ 5.4,
      site == "33U" & tag_id == "2496" ~ 9.0,
      site == "33U" & tag_id == "2563" ~ 6.6,
      site == "75M" & tag_id == "804" ~ 12.5,
      site == "75U" & tag_id == "987" ~ 24.8,
      site == "75U" & tag_id == "988" ~ 8.5,
      site == "75U" & tag_id == "1184" ~ 8.6,
      site == "75U" & tag_id == "1320" ~ dbh[which(site == "75U" & tag_id == "1321")],
      site == "75U" & tag_id == "1321" ~ dbh[which(site == "75U" & tag_id == "1320")],
      site == "100U" & tag_id == "1908" ~ 11.9,
      site == "100U" & tag_id == "1910" ~ 10.2,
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

#### 2026 ----

# Load trees added from paper
added_2026 <- read_csv(
  here("data", "raw", "restoration", "2026", "additions_overstory_2026.csv"),
  col_types = cols(.default = "c")
) |>
  mutate(
    treatment = order_letters(plot),
    tag_id = if_else(tag %in% ".", NA, tag)
  )

# Load and standardize entered trees
overstory_2026 <- read_csv(
  here("data", "extracted", "restoration", "2026", "vegetation_overstory.csv"),
  col_types = cols(.default = "c"),
  name_repair = "unique_quiet"
) |>
  rename_with(str_to_lower) |>
  rename(field_note = last_col()) |>
  mutate(
    row = row_number(),
    site = str_to_upper(str_trim(site)),
    treatment = order_letters(plot),
    tag_id = if_else(tag %in% ".", NA, str_remove(tag, "\\.0$"))
  )

# Replace blank rows with the trees added from paper
overstory_2026 <- overstory_2026 |>
  anti_join(added_2026 |> filter(!is.na(tag_id)), by = c("site", "tag_id")) |>
  bind_rows(added_2026)

# Correct tags, species codes, and DBH
overstory_2026 <- overstory_2026 |>
  mutate(
    dbh = as.numeric(if_else(dbh %in% c(".", "-"), NA, dbh)),
    tag_id = case_when(
      site == "33U" & tag_id == "510" ~ "3005",
      site == "33U" & tag_id == "511" ~ "3006",
      site == "33U" & tag_id == "2342" ~ "3012",
      site == "75M" & tag_id == "643" & near(dbh, 8.8) ~ "647",
      .default = tag_id
    ),
    dbh = if_else(site == "33U" & tag_id %in% "2436", 8.3, dbh),
    species = case_when(
      species == "casame" ~ "casden",
      species == "qurmon" ~ "quemon",
      species == "." ~ NA,
      .default = species
    )
  )

# Remove trees entered twice
overstory_2026 <- overstory_2026 |>
  mutate(copy = row_number(), .by = c(site, tag_id)) |>
  filter(
    !(site == "100U" & treatment == "FH" & !is.na(tag_id) & copy > 1),
    !(site == "33U" & tag_id %in% "3012" & copy > 1),
    !(site == "100U" & tag_id %in% "2185")
  )

# Add dead trees with no tags that were missed during data entry
overstory_2026 <- overstory_2026 |>
  bind_rows(
    tribble(
      ~site, ~treatment, ~species, ~dbh, ~comments,
      "33U", "BH", "quemon", 6.8, "dead",
      "33U", "BH", "unknown", 13.6, "dead"
    )
  )

# Correct a species typo
overstory_2026 <- overstory_2026 |>
  mutate(species = if_else(species %in% "my", "nyssyl", species))

#### Both Years ----

# Use the 2026 species for 2025 trees, except two that may not be the same tree
overstory_2025 <- overstory_2025 |>
  left_join(
    overstory_2026 |>
      filter(!is.na(species)) |>
      select(site, tag_id, species_2026 = species),
    by = c("site", "tag_id"),
    na_matches = "never"
  ) |>
  mutate(
    species = if_else(
      is.na(species_2026) |
        (site == "75U" & tag_id %in% "1478") |
        (site == "100U" & tag_id %in% "1624"),
      species, species_2026
    )
  ) |>
  select(-species_2026)