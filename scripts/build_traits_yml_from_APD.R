
# XXX need to change triple quotes (''') to single quotes ('). During read/write, '{count}/{count}' becomes '''{count}/{count}'''

library(purrr)
library(dplyr)
library(readr)
library(stringr)
library(traits.build)


# The APD release this build is pinned to. APD is a versioned, citable vocabulary
# (Wenk et al. 2024, doi:10.1038/s41597-024-03368-z), so a build should record
# which release it used. Bump this deliberately, and re-run, when APD releases.
apd_version <- "3.0.0"

# Read the *published* copies, not the APD repo's working tree.
# raw.githubusercontent.com/.../master/ was doing two things badly at once: it
# picked up whatever happened to be on master, which is not necessarily a release,
# and it hard-coded where APD keeps its files inside its own repo -- so tidying
# that repo broke this build. These URLs are APD's published interface and do not
# move; the versioned path also means this build is reproducible.
path_APD <- sprintf("https://traitecoevo.github.io/APD/release/%s", apd_version)

# The trait hierarchy used to be the one table read from APD's repo rather than
# its release: it is an *input* table, not a build product, so no snapshot carried
# it. APD's `make release` snapshots it from 2.1.1 onwards, so it comes from the
# same pinned release as everything else now and this build has no dependency on
# any branch of that repo. (2.1.0 and earlier have no copy -- pinning back that
# far means restoring the raw.githubusercontent.com path.)
path_APD_data <- path_APD

trait_groups <- readr::read_csv(file.path(path_APD_data, "APD_trait_hierarchy.csv"), show_col_types = FALSE) %>%
  dplyr::select(trait_groupings = label, hierarchy) %>%
  dplyr::filter(!is.na(hierarchy)) %>%
  dplyr::mutate(trait_group = stringr::str_replace_all(hierarchy, " \\<", ";")) %>%
  dplyr::select(-hierarchy)

# A trait can sit in several trait groups (`plant_growth_form` is a whole plant
# phenotype, whole plant morphology and stem morphology trait). Join on the whole
# `trait_groupings` string and those traits match no row, so they silently lost
# their `trait_group` (147 traits in APD 3.0.0). Instead, look up each group's
# chain (most specific first) and combine them, keeping each term at its last
# position: an ancestor shared by several groups is listed once, after all of
# its descendants. A listed group that is already an ancestor of another listed
# group (`plant_spinescence`: leaf shape trait and plant structure morphology
# trait) is dropped, so its chain is not split.
combine_trait_groups <- function(trait_groupings) {
  purrr::map_chr(trait_groupings, function(groupings) {
    if (is.na(groupings)) {
      return(NA_character_)
    }
    groups <- stringr::str_trim(stringr::str_split(groupings, ";")[[1]])
    chains <- trait_groups$trait_group[match(groups, trait_groups$trait_groupings)]
    if (anyNA(chains)) {
      stop("Trait group not in APD_trait_hierarchy.csv: ",
           paste(groups[is.na(chains)], collapse = ", "))
    }
    chains <- stringr::str_split(chains, ";") %>% purrr::map(stringr::str_trim)
    # A group listed alongside one of its own descendants adds nothing: drop it
    redundant <- purrr::map_lgl(seq_along(groups), function(i) {
      any(purrr::map_lgl(chains[-i], ~ groups[i] %in% .x))
    })
    terms <- unlist(chains[!redundant])
    paste(rev(unique(rev(terms))), collapse = "; ")
  })
}

APD <- 
  read_csv(file.path(path_APD, "APD_traits.csv"), show_col_types = FALSE) %>%
  mutate(
    description = ifelse(is.na(description), description_encoded, paste0(description_encoded, ";", description)),
    units = ifelse(str_starts(units, fixed("{")), sprintf("'%s'", units),units),
    Entity_URI = paste0("https://w3id.org/APD/traits/", identifier),
    # APD names a trait's value type with a label and identifier, e.g.
    # `continuous variable [STATO_0000251]`; map each to its traits.build type
    trait_type = dplyr::case_when(
      grepl("[STATO_0000251]", trait_type, fixed = TRUE) ~ "numeric",
      grepl("[STATO_0000252]", trait_type, fixed = TRUE) ~ "categorical",
      grepl("[glossary_40126]", trait_type, fixed = TRUE) ~ "monthly_presence",
      grepl("[NCIT_C25704]", trait_type, fixed = TRUE) ~ "text"
    ),
    allowed_values_levels = ifelse(trait_type == "categorical", "add_in", NA),
    across(c(structure_measured, characteristic_measured, keywords, trait_groupings),
           ~ stringr::str_replace_all(.x, " \\[[:graph:]+\\]", ""))
  ) %>%
  dplyr::mutate(trait_group = combine_trait_groups(trait_groupings)) %>%
  select(trait,
         label,
         description,
         comments,
         type = trait_type,
         units,
         allowed_values_min,
         allowed_values_max,
         allowed_values_levels,
         structure_measured,
         keywords,
         trait_group,
         characteristic_measured,
         entity_URI = Entity
  ) %>%
  arrange(entity_URI)

if (anyNA(APD$type)) {
  stop("APD value type not recognised for: ", paste(APD$trait[is.na(APD$type)], collapse = ", "))
}

value_levels <- read_csv(file.path(path_APD,"APD_categorical_values.csv"), show_col_types = FALSE) %>%
  mutate(
    description = ifelse(is.na(categorical_trait_synonyms),
                         categorical_trait_description,
                         paste0(categorical_trait_description, " (Synonyms, ", categorical_trait_synonyms, ")"))
  ) %>%
  select(trait_cat = trait,
         label = allowed_values_levels,
         description
  )

# why do we start with traits.yml? Doesn't work if new traits without entity_URI, since that comes from APD first
traits <- get_schema("config/traits.yml", I("traits"))



vars <- c("entity_URI", "label", "description", "comments", "type", "units", "allowed_values_min", "allowed_values_max", "allowed_values_levels", "structure_measured", "keywords", "trait_group", "characteristic_measured")

traits <- list()
traits$description <- "Names and details of plant traits included in the AusTraits compilation"
traits$type <- "list"

traits$elements <-  
  APD %>%
  mutate(units = str_replace_all(units, "'", "")) %>%
  split(APD$entity_URI) %>% # turn into list, 1 element for each row
  # reprocess rows into a list
  map(~ .x %>% 
        # variables in specified order
        select(all_of(vars)) %>%
        # remove NAs
        select(where(~ !is.na(.x))) %>%
        # as a list
        as.list()
  )

# rename with trait name
all.equal(names(traits$elements), APD$entity_URI)
names(traits$elements) <- APD$trait


# for categorical traits, add allowable values
for(trait in names(traits$elements)) {
  if(traits$elements[[trait]][["type"]] == "categorical") {  
    
    allowed_values_levels<-      
      value_levels %>% 
      filter(trait_cat == trait) %>% 
      select(label, description) %>%
      arrange(label) %>%
      pivot_wider(names_from = label, values_from = description)
    
    if(nrow(allowed_values_levels) > 0) {
      traits$elements[[trait]][["allowed_values_levels"]] <-
        allowed_values_levels %>% as.list()
    } else {
      # No values in APD: drop the `add_in` placeholder rather than publish it
      traits$elements[[trait]][["allowed_values_levels"]] <- NULL
    }
  }
}

# This code is not being used, because it makes the traits.yml file too long
# Retaining code for possible use when traits.yml is read into 
# the AusTraits Data Portal and we want to be able to separate the information
# in these fields into the individual values.  
#
# for(trait in names(traits$elements)) {
#  for(v in c("keywords", "structure_measured", "characteristic_measured", "trait_group"))
#    traits$elements[[trait]][[v]] <- traits$elements[[trait]][[v]] 
#    %>% str_split(";") %>% map(~ str_trim(.x)) %>%  unlist()
#}

# The four twelve-month phenology traits, typed categorical with no values
# before APD typed them month presence, used to have their `add_in` placeholder
# deleted here by name; the loop above now drops any placeholder left without
# values (traitecoevo/traits.build#87).

yaml::write_yaml(list(traits = traits), "config/traits.yml")
