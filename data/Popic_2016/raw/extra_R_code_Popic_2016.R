# Builds data/Popic_2016/data.csv from the contributors' xlsx.
#
# Sheet "Visitation data" lists the animal taxa recorded visiting Crotalaria
# cunninghamii flowers, one row per visitor taxon or group, pooled across the three
# study sites (MC, KS, FR) in June-July 2011. Sheet "Source Information" holds the
# study details used in metadata.yml.
#
# The contributors' four columns are kept as they are (read with readxl, so values
# are not rounded or altered by an Excel csv export). Added columns:
#   location_name        metadata.yml location (records pooled across three sites)
#   visitor_taxon_name   Visitor species without the trailing non-breaking spaces some
#                        cells carry
#   morphospecies_count  number of visitor species the row stands for, from Notes
#                        (e.g. "four morphotypes" for ant, "5 species" for wasp);
#                        rows naming one taxon are 1. Sums to the 23 visitor species
#                        reported in the paper's Results.
#   foraging_behaviour   how the visitor took nectar, as described in the paper's
#                        Results (Flower visitors): honeyeaters "foraged for nectar by
#                        probing the base of the flower"; the two rodents "accessed
#                        nectar by puncturing the calyx of a flower". Blank for the
#                        invertebrates, whose behaviour is not given per group.
#   flower_visitor       mapped value: the contributors' "Visitor trait value", except
#                        Hylaeus (Colletidae) bees, which map to the more specific
#                        level colletidae
#   collection_date      June-July 2011 for the visitor survey
#
# Rows for the paper's own measurements are then added from raw/trait_data.csv
# (transcribed from the PDF), pivoted to one row per location x collection_date x
# time_of_day x visitor_exclusion, with Plant holding the taxon name. Each trait
# column has a companion _SE and _n column where the paper gives them. Rows of
# trait_data.csv with no value (figure-only numbers) are left out. The Fig. 2
# nectar volumes and sugar contents (°Brix) in trait_data.csv come from the
# authors' spreadsheet raw/Popic et al 2016 Fig 2.xlsx.
#
# Run from the repo root: Rscript data/Popic_2016/raw/extra_R_code_Popic_2016.R

library(dplyr)

f <- "data/Popic_2016/raw/Popic et al 2016 Crotalaria cunninghamii floral visitors.xlsx"

raw <- readxl::read_excel(f, sheet = "Visitation data", col_types = "text")

stopifnot(identical(names(raw), c("Plant", "Visitor trait value", "Visitor species", "Notes")))

out <- raw |>
  mutate(
    location_name = "Cravens Peak and Ethabuka Reserves",
    visitor_taxon_name = trimws(`Visitor species`, whitespace = "[\\h\\v]"),
    morphospecies_count = case_when(
      `Visitor trait value` == "ant" ~ "4",
      `Visitor species` == "bees" ~ "4",
      `Visitor trait value` == "wasp" ~ "5",
      TRUE ~ "1"
    ),
    foraging_behaviour = case_when(
      `Visitor trait value` == "honeyeater" ~ "probing",
      `Visitor trait value` == "rodent" ~ "calyx puncturing"
    ),
    flower_visitor = if_else(
      grepl("^Hylaeus", `Visitor species`), "colletidae", `Visitor trait value`
    ),
    collection_date = "2011-06/2011-07"
  )

stopifnot(
  nrow(out) == 13,
  sum(as.numeric(out$morphospecies_count)) == 23,
  sum(out$flower_visitor == "colletidae") == 2
)

paper <- readr::read_csv("data/Popic_2016/raw/trait_data.csv", col_types = readr::cols(.default = "c")) |>
  filter(!is.na(trait_value_clean)) |>
  mutate(
    value = coalesce(trait_value, trait_value_clean),
    SE = error_value
  ) |>
  select(
    Plant = taxon_name, location_name, collection_date, time_of_day, visitor_exclusion,
    trait, value, SE, n
  ) |>
  tidyr::pivot_wider(
    names_from = trait,
    values_from = c(value, SE, n),
    names_glue = "{trait}_{.value}"
  ) |>
  rename_with(~ sub("_value$", "", .x)) |>
  select(where(~ !all(is.na(.x))))

trait_order <- unique(readr::read_csv("data/Popic_2016/raw/trait_data.csv", col_types = readr::cols(.default = "c"))$trait)
trait_cols <- unlist(lapply(trait_order, function(t) intersect(paste0(t, c("", "_SE", "_n")), names(paper))))

paper <- paper |>
  select(Plant, location_name, collection_date, time_of_day, visitor_exclusion, all_of(trait_cols))

stopifnot(nrow(paper) == 11)

out <- bind_rows(out, paper) |>
  relocate(collection_date, time_of_day, visitor_exclusion, .after = location_name)

readr::write_csv(out, "data/Popic_2016/data.csv", na = "")
