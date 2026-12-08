# NVIS_2026: split AusTraits_growth_forms into one value per column
#
# AusTraits_growth_forms lists a taxon's plant_growth_form values with the number of
# datasets reporting each, most common first ("shrub (3); herb (1); subshrub (1)").
# This script writes them to AusTraits_growth_form_1, _2 and _3 (a fourth or later value
# is not kept). The most common value matching the first NVIS growth form (NVIS_growthform_1)
# is moved to the front, so both traits list the same form first; the others keep their order.
#
# Run from the repo root after replacing raw/NVIS_growthforms_APC_taxa_202611.csv (or its
# successor) with a new output of raw/NVIS_AusTraits_growth_form_mapping_202610.qmd:
#   source("data/NVIS_2026/raw/extra_R_code_NVIS_2026.R")
# data.csv is rebuilt from the raw file, so the script is safe to re-run.

library(dplyr)
library(purrr)
library(readr)
library(stringr)

raw_file <- "data/NVIS_2026/raw/NVIS_growthforms_APC_taxa_202611.csv"

# AusTraits plant_growth_form values that correspond to each NVIS growth form
# (seagrass, epiphyte and aquatic have none: the AusTraits values keep their order)
nvis_to_austraits <- list(
  "tree"                    = "tree",
  "tree mallee"             = "mallee",
  "mallee shrub"            = "mallee",
  "shrub"                   = c("shrub", "basal_large"),
  "heath shrub"             = c("shrub", "basal_large"),
  "chenopod shrub"          = c("shrub", "subshrub"),
  "samphire shrub"          = c("shrub", "subshrub"),
  "forb"                    = c("herb", "geophyte", "subshrub"),
  "vine"                    = c("climber", "climber_herbaceous", "climber_woody"),
  "tussock grass"           = c("tussock", "graminoid"),
  "other_grasses_spreading" = "graminoid",
  "other grass"             = "graminoid",
  "hummock grass"           = "hummock",
  "sedge"                   = c("graminoid", "tussock", "herb", "geophyte"),
  "rush"                    = c("graminoid", "tussock", "herb", "geophyte"),
  "fern"                    = c("fern", "lycophyte"),
  "tree-fern"               = c("palmoid", "fern"),
  "palm"                    = c("palmoid", "basal_large"),
  "cycad"                   = c("palmoid", "basal_large"),
  "grass-tree"              = c("palmoid", "basal_large")
)

# NVIS growth forms whose AusTraits equivalent is a more specific value: that value goes
# first when present, before a more common general one ("graminoid (2); tussock (1)")
prefer_specific <- list(
  "tussock grass" = "tussock",
  "tree-fern"     = "palmoid"
)

order_forms <- function(forms, nvis_1) {
  if (is.na(forms) || forms == "") return(rep(NA_character_, 3))
  values <- str_remove(str_split(forms, "; ")[[1]], " \\(\\d+\\)$")
  matches <- nvis_to_austraits[nvis_1][[1]]
  first <- which(values %in% prefer_specific[nvis_1][[1]])[1]
  if (is.na(first)) first <- which(values %in% matches)[1]
  if (!is.na(first)) values <- c(values[first], values[-first])
  values[1:3]
}

data <- read_csv(raw_file, col_types = cols(.default = col_character()),
                 na = character(), trim_ws = FALSE)

austraits_forms <- map2(data$AusTraits_growth_forms, data$NVIS_growthform_1, order_forms) |>
  do.call(what = rbind)

data |>
  mutate(
    AusTraits_growth_form_1 = austraits_forms[, 1],
    AusTraits_growth_form_2 = austraits_forms[, 2],
    AusTraits_growth_form_3 = austraits_forms[, 3]
  ) |>
  write_csv("data/NVIS_2026/data.csv", na = "")
