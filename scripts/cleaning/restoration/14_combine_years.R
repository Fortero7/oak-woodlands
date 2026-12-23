# Combine 2025 and 2026 restoration vegetation data and save clean files

library(tidyverse)
library(here)

# Run the cleaning scripts
c(
  "02_clean_overstory.R",
  "04_clean_large_midstory.R",
  "06_clean_small_midstory.R",
  "08_clean_seedlings.R",
  "10_clean_cover.R",
  "12_clean_duff_depth.R"
) |>
  walk(\(x) source(here("scripts", "cleaning", "restoration", x)))

# Add a column for each treatment
add_treatments <- function(data) {
  data |>
    mutate(
      burn = str_detect(treatment, "B"),
      fence = str_detect(treatment, "F"),
      herbicide = str_detect(treatment, "H"),
      mastication = str_detect(treatment, "M"),
      .after = treatment
    )
}

#### Overstory ----

overstory <- bind_rows(
  overstory_2025 |>
    select(site, treatment, tag_id, species, dbh, comments = Comments) |>
    mutate(year = 2025),
  overstory_2026 |>
    select(site, treatment, tag_id, species, dbh, comments, field_note) |>
    mutate(year = 2026)
)

# Flag trees that changed by about 2 inches or more between years
suspect_trees <- overstory |>
  filter(!is.na(tag_id), !is.na(dbh)) |>
  summarise(
    years = n_distinct(year),
    change = max(dbh) - min(dbh),
    .by = c(site, tag_id)
  ) |>
  filter(years == 2, change > 1.95)

overstory <- overstory |>
  mutate(suspect_dbh = paste(site, tag_id) %in% paste(suspect_trees$site, suspect_trees$tag_id))

#### Large Midstory ----

large_midstory <- bind_rows(
  large_midstory_2025 |>
    select(site, treatment, subplot, tag_id, species, dbh, empty, comments = Comments) |>
    mutate(year = 2025),
  large_midstory_2026 |>
    select(site, treatment, subplot, tag_id, species, dbh, empty, comments, entry_note) |>
    mutate(year = 2026)
)

#### Small Midstory ----

small_midstory <- bind_rows(
  small_midstory_2025 |>
    select(site, treatment, transect, size_class, species, count, empty, comments = Comments) |>
    mutate(year = 2025, assumed_empty = FALSE),
  small_midstory_2026 |>
    select(site, treatment, transect, size_class, species, count, empty, assumed_empty, comments) |>
    mutate(year = 2026)
)

#### Seedlings ----

seedlings <- bind_rows(
  seedlings_2025 |>
    select(site, treatment, subplot, quadrat, species, count, empty, comments = Comments) |>
    mutate(year = 2025, assumed_empty = FALSE),
  seedlings_2026 |>
    select(site, treatment, subplot, quadrat, species, count, empty, assumed_empty) |>
    mutate(year = 2026)
)

#### Understory Cover ----

cover <- bind_rows(
  cover_2025 |>
    rename_with(str_to_lower, c(Trees:Litter, Comments)) |>
    select(site, treatment, subplot, quadrat, trees:litter, comments, cover_note) |>
    mutate(year = 2025),
  cover_2026 |>
    select(site, treatment, subplot, quadrat, trees:litter, comments, cover_note) |>
    mutate(year = 2026)
)

#### Duff Depth ----

duff_depth <- bind_rows(
  duff_depth_2025 |>
    select(site, treatment, quadrant, depth, comments = Comments) |>
    mutate(year = 2025),
  duff_depth_2026 |>
    select(site, treatment, quadrant, depth, comments) |>
    mutate(year = 2026)
)

#### Save ----

clean_data <- list(
  overstory = overstory,
  large_midstory = large_midstory,
  small_midstory = small_midstory,
  seedlings = seedlings,
  understory_cover = cover,
  duff_depth = duff_depth
) |>
  map(\(x) x |> relocate(year) |> add_treatments() |> arrange(year, site, treatment))

dir.create(here("data", "clean", "restoration"), recursive = TRUE, showWarnings = FALSE)

iwalk(clean_data, \(x, name) {
  write_csv(x, here("data", "clean", "restoration", paste0("vegetation_", name, ".csv")), na = "")
})

# Rows and plots saved for each dataset
clean_data |>
  map(\(x) x |> summarise(rows = n(), plots = n_distinct(site, treatment), .by = year)) |>
  list_rbind(names_to = "dataset") |>
  pivot_wider(names_from = year, values_from = c(rows, plots))

# Number of suspect trees
nrow(suspect_trees)