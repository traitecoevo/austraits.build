# Writes data/Hickman_2023/data.csv from the author's workbook raw/Data- Grevillea (raw).xlsx.
# Run from the repo root.
#   - Stacks the six site sheets (one row per leaf, 10 leaves x 10 plants per site); the
#     "All data" sheet (site means) and each sheet's Mean/SD rows are not copied.
#   - Column headers differ slightly in case and wording between sheets; they are written
#     with one common spelling.
#   - The Dinner Plains sheet has its "Width (mm)" and "Length (mm)" headers swapped (values
#     of ~13 mm sit under Width, ~1 mm under Length); columns are named by position, so
#     column 2 is written as Length, matching the author's site means on the "All data" sheet.
#   - Individual is given only on each plant's first leaf row; it is filled down, and
#     individual_id is site + Individual.
#   - The per-plant columns (leaf weights, LDMC, height, stem density, stem mass and volume)
#     sit on the plant's first leaf row only, as in the workbook. The "Dry weight (mg)"
#     formula column shows 0 on the other rows; those zeros are blanked.
#   - "NA" in Surface area is read as missing, as is a stray repeat of the "dry mass (g)" /
#     "volume (mL???)" header text on one Falls Creek leaf row (plant 5) in the stem columns.
#   - collection_date is each sheet's "Date collected" (Excel serial date). The Mt Buffalo
#     sheet has no date; the paper says sampling was in February and December 2020 and
#     the other five sheets are dated February-March 2020, so Mt Buffalo is given 2020-12.

library(readxl)
library(dplyr)
library(readr)

file <- "data/Hickman_2023/raw/Data- Grevillea (raw).xlsx"
sites <- c("Falls Creek", "Mt Bogong", "Buckety Plains", "Dinner Plains", "Mt Hotham", "Mt Buffalo")

col_names <- c(
  "Individual", "Length (mm)", "Width (mm)", "Thickness (mm)", "Wet weight (g)",
  "Dry weight (g)", "Dry weight (mg)", "LDMC (mg g-1)", "Height (cm)",
  "Wood Density (g/cm3)", "Dry mass (g)", "Volume (cm3)", "Surface area"
)

read_site <- function(site) {
  all <- read_excel(file, sheet = site, col_names = FALSE, col_types = "text", .name_repair = "minimal")
  stopifnot(all[[1]][2] == "Individual", all[[1]][103] %in% c("Mean"))

  d <- read_excel(file, sheet = site, range = cell_rows(3:102), col_names = FALSE,
                  na = c("", "NA"), .name_repair = "minimal")[1:13]
  names(d) <- col_names
  if (site == "Dinner Plains") {
    stopifnot(all[[2]][2] == "Width (mm)", all[[3]][2] == "Length (mm)")
  }

  date_row <- which(all[[1]] == "Date collected") + 1
  date <- suppressWarnings(as.numeric(all[[1]][date_row]))
  date <- if (is.na(date)) "2020-12" else format(as.Date(date, origin = "1899-12-30"))

  d |>
    mutate(across(everything(), \(x) suppressWarnings(as.numeric(x)))) |>
    tidyr::fill(Individual) |>
    mutate(
      `Dry weight (mg)` = if_else(is.na(`Dry weight (g)`), NA_real_, `Dry weight (mg)`),
      site = site,
      individual_id = paste(site, Individual),
      collection_date = date,
      .before = 1
    )
}

data <- bind_rows(lapply(sites, read_site))

stopifnot(nrow(data) == 600, all(table(data$individual_id) == 10))

write_csv(data, "data/Hickman_2023/data.csv", na = "")
