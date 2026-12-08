# Fetch the data for AVH_2026_notes and write its locations. Neither is in git yet.
#
#   Rscript data/AVH_2026_notes/raw/prepare.R [n]    # from the repository root; n = a random sample of n records
#
# The data are long, one row per value, in the folder data.parquet/, one file per group of traits, which traits.build
# reads together (traits.build#346). height.parquet is plant height, reproductive height and climbing height read from
# the AVH label notes by Claude Haiku 5.5. Only the values to include are in it: the label-note pipeline
# (austraits/projects/2026 AVH label notes/code/ on the AusTraits Google Drive) builds every value
# (long/height_all.parquet) through traits.build outside this repository, flags values (review/flags_height.csv) and
# applies curators' decisions (review/decisions.csv); a flagged value is left out until a decision keeps it. The files
# are in Elizabeth Wenk's OneDrive library (AVH_records/second_pass_label_notes/); set AVH_NOTES_DIR to read them
# from elsewhere. Locations go to locations.parquet, one row per distinct place.

args <- commandArgs(TRUE)
src <- Sys.getenv("AVH_NOTES_DIR", file.path(
  "~/Library/CloudStorage/OneDrive-SharedLibraries-UNSW",
  "Elizabeth Wenk - austraits.build-data.scraping.scripts.data/AVH_records/second_pass_label_notes"))
dir <- "data/AVH_2026_notes"
stopifnot(dir.exists(dir))

# A dataset holds its data in one form only: clear what an earlier run left
unlink(file.path(dir, c("data.csv", "locations.csv", "data.parquet")), recursive = TRUE)
out <- file.path(dir, "data.parquet")
dir.create(out)

from <- file.path(src, "long", "height.parquet")
data <- nanoparquet::read_parquet(from)
if (length(args)) {
  n <- suppressWarnings(as.integer(args[1]))
  stopifnot("n must be a positive whole number" = !is.na(n) && n > 0)
  set.seed(7122026)
  ids <- unique(data$recordID)
  records <- sample(ids, min(n, length(ids)))
  data <- data[data$recordID %in% records, ]
  nanoparquet::write_parquet(data, file.path(out, "height.parquet"))
} else {
  stopifnot(file.copy(from, file.path(out, "height.parquet")))
}

# the location names custom_R_code makes, one row per distinct place
loc <- unique(data.frame(lat = round(data$decimalLatitude, 6), lon = round(data$decimalLongitude, 6)))
loc <- data.frame(location_name = paste0("at_", loc$lat, "_deg_lat_and_", loc$lon, "_deg_long"),
                  `latitude (deg)` = loc$lat, `longitude (deg)` = loc$lon, check.names = FALSE)
loc <- loc[!duplicated(loc$location_name), ]
nanoparquet::write_parquet(loc[order(loc$location_name), ], file.path(dir, "locations.parquet"))
cat(length(unique(data$recordID)), "records,", nrow(data), "values,", nrow(loc), "locations\n")
