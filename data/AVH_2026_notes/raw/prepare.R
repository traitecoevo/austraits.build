# Fetch the data for AVH_2026_notes and write locations.csv from it. Neither is in git.
#
#   Rscript data/AVH_2026_notes/raw/prepare.R [n]    # from the repository root; n = a random sample of n records
#
# The data are long, one row per value, one file per group of traits: long/height.parquet (82 MB; height.csv beside
# it is the same table) is plant height, reproductive height and climbing height read from the AVH label notes by
# Claude Haiku 5.5. Only the values to include are in it: extraction/review_long.R in
# traitecoevo/ms-austraits-height-data builds every value (long/height_all.parquet) through traits.build outside this
# repository, flags values (review/flags_height.csv) and applies curators' decisions (review/decisions.csv); a flagged
# value is left out until a decision keeps it. All are kept in Elizabeth Wenk's OneDrive library
# (AVH_records/second_pass_label_notes/). Set AVH_NOTES_DIR to read them from elsewhere. Until traits.build reads
# Parquet (traits.build#346), the CSV is copied in as data.csv.

args <- commandArgs(TRUE)
src <- Sys.getenv("AVH_NOTES_DIR", file.path(
  "~/Library/CloudStorage/OneDrive-SharedLibraries-UNSW",
  "Elizabeth Wenk - austraits.build-data.scraping.scripts.data/AVH_records/second_pass_label_notes"))
dir <- "data/AVH_2026_notes"
stopifnot(dir.exists(dir))

data <- arrow::read_parquet(file.path(src, "long", "height.parquet"))
if (length(args)) {
  set.seed(7122026)
  records <- sample(unique(data$recordID), as.integer(args[1]))
  data <- data[data$recordID %in% records, ]
  readr::write_csv(data, file.path(dir, "data.csv"), na = "")
} else {
  stopifnot(file.copy(file.path(src, "long", "height.csv"), file.path(dir, "data.csv"), overwrite = TRUE))
}

# the location names custom_R_code makes, one row per distinct place
loc <- unique(data.frame(lat = round(data$decimalLatitude, 6), lon = round(data$decimalLongitude, 6)))
loc <- data.frame(location_name = paste0("at_", loc$lat, "_deg_lat_and_", loc$lon, "_deg_long"),
                  `latitude (deg)` = loc$lat, `longitude (deg)` = loc$lon, check.names = FALSE)
loc <- loc[!duplicated(loc$location_name), ]
readr::write_csv(loc[order(loc$location_name), ], file.path(dir, "locations.csv"))
cat(length(unique(data$recordID)), "records,", nrow(data), "values,", nrow(loc), "locations\n")
