library(tidyverse)

# Pivots the contributor's plant-visitor matrix (one row per visitor taxon, one
# column per plant taxon, "X" = visit recorded) to one row per plant x visitor.
# The visitor's flower_visitor value is mapped from `Species` via substitutions
# in metadata.yml; `visitor_taxon_name` is the same name with the spelling of
# Apis mellifera corrected, for the flower visitor taxon name context.
# Canola (Brassica napus) is the adjacent crop, so its records are captive_cultivated.

read_csv("data/Sevenello_2026_2/raw/Dataset_sevenello_mayfield_group.csv",
         col_types = cols(.default = "c")) -> Sevenello_2026_2_data

Sevenello_2026_2_data |>
  pivot_longer(cols = -c(Taxa, Family, Species, AusTrait, `Sample size`),
               names_to = "taxon_name", values_to = "value") |>
  filter(value == "X") |>
  mutate(
    taxon_name = str_trim(taxon_name),
    visitor_taxon_name = str_replace(Species, "^Apis melifera$", "Apis mellifera"),
    basis_of_record = if_else(taxon_name == "Brassica napus", "captive_cultivated", "field")
  ) |>
  write_csv("data/Sevenello_2026_2/data.csv")
