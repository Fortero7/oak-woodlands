# Extract restoration workbook sheets to CSVSV

library(tidyverse)
library(readxl)
library(here)

# Find the workbooks
files <- list.files(
  here("data", "raw", "restoration"),
  pattern = "^[^~].*\\.xlsx$",
  recursive = TRUE,
  full.names = TRUE
)

# List every sheet and build its CSV path
sheets <- tibble(path = files) |>
  mutate(
    year = basename(dirname(path)),
    workbook = tools::file_path_sans_ext(basename(path)),
    sheet = map(path, excel_sheets)
  ) |>
  unnest(sheet) |>
  mutate(
    sheet_name = sheet |>
      str_to_lower() |>
      str_replace_all("[^a-z0-9]+", "_") |>
      str_remove_all("^_|_$"),
    csv = here(
      "data", "extracted", "restoration", year,
      paste0(workbook, "_", sheet_name, ".csv")
    )
  )

# Create the output folders
walk(unique(dirname(sheets$csv)), \(d) {
  dir.create(d, recursive = TRUE, showWarnings = FALSE)
})

# Save each sheet as text, with its header as the first row
pwalk(sheets, \(path, sheet, csv, ...) {
  read_excel(
    path,
    sheet = sheet,
    col_names = FALSE,
    col_types = "text",
    .name_repair = \(x) paste0("col", seq_along(x))
  ) |>
    write_csv(csv, na = "", col_names = FALSE)
})