# The December test (PREREGISTRATION.md section 11, amendment of 2026-11-23,
# point 4). Committed before the 2026-12-07 snapshot existed, so every choice
# below was fixed without sight of the data it reads.
#
# The snapshots of 2026-11-07 and 2026-12-07 count disjoint 30-day windows,
# both before the wave's. The Spearman correlation of their counts on the
# calibration books estimates how much of the counter's floor persists from
# one month to the next. Registered reading, on the calibration books' point
# estimate: below 0.3, mostly month-to-month noise; above 0.7, mostly a
# persistent property of each book, and the label is reconsidered by
# amendment before 2027-01-01; 0.3 to 0.7, both. The same correlation is
# reported for all eligible books and for the bottom quintile.
#
# Choices the registration left open, fixed here (R/floorPersistence.R):
# * Books: English texts (Type "Text", Language exactly "en", as section 3)
#   in both snapshots. Zero counts are kept: a book counted 0 is observed.
# * Calibration books: those with downloads == 0 in the 2018 SPGC metadata
#   (as data-raw/floor-calibration.R, which dropped 2026 zeros; this keeps them).
# * All eligible books, provisionally: section 3 as far as it applies before
#   the freeze, from the catalogue given: issued on or before 2026-10-08, so
#   that both windows are complete, and in at least one genre stratum by the
#   subject-heading map. Extractable text (criterion 4) is not checked.
# * Bottom quintile: the eligible books at or below the 20th percentile of
#   the 2026-11-07 count. Selecting on one window's count restricts its range
#   and regresses it to the mean, so this correlation reads low by design;
#   it is the first point of point 3's curve, not a separate test.
# * A 95% percentile bootstrap interval (1,000 resamples of books, seed
#   20261207) is reported beside each estimate. It does not change the
#   reading, which the registration fixed on the point estimate.
# * The catalogue: one retrieved on or after the second snapshot date, its
#   SHA-256 recorded with the result.
#
#   Rscript data-raw/december-test.R --spgc=SPGC-metadata-2018-07-18.csv \
#       --catalogue=pg_catalog.csv.gz
#
# Writes data-raw/december-test-2026-12-07.csv and .txt (the result and its
# provenance), refusing to overwrite them. --rehearse=DIR reads snapshots from
# DIR instead, skips the SPGC md5 check and writes to a temporary directory,
# so the script can be exercised on synthetic data and never stand in for
# the test.

suppressMessages(library(dplyr))
pkgload::load_all(quiet = TRUE)

first_date <- as.Date("2026-11-07")
second_date <- as.Date("2026-12-07")
issued_by <- first_date - 30

args <- commandArgs(trailingOnly = TRUE)
opt <- function(name) {
  v <- sub(paste0("^--", name, "="), "", grep(paste0("^--", name, "="), args, value = TRUE))
  if (length(v) == 1) v else NA_character_
}
rehearse <- opt("rehearse")
snapshot_dir <- if (is.na(rehearse)) "data-raw/snapshots" else rehearse
for (name in c("spgc", "catalogue")) {
  if (is.na(opt(name)) || !file.exists(opt(name))) {
    stop("--", name, "= must name an existing file. See the header of ",
         "data-raw/december-test.R.", call. = FALSE)
  }
}

snapshot <- function(date) {
  path <- file.path(snapshot_dir, format(date), "downloads.csv.gz")
  if (!file.exists(path)) {
    stop("No snapshot at ", path, ". The test needs both ", first_date, " and ",
         second_date, "; run it once the second has been collected and copied ",
         "here.", call. = FALSE)
  }
  readr::read_csv(path, col_types = readr::cols(gutenberg_id = "i", downloads = "i",
                                                .default = "c"))
}
first <- snapshot(first_date)
second <- snapshot(second_date)

spgc_md5 <- digest::digest(opt("spgc"), algo = "md5", file = TRUE)
if (is.na(rehearse) && spgc_md5 != "a2d5f325f13846cbec2fd21d982b4ef4") {
  stop("The SPGC metadata's md5 is ", spgc_md5, ", not Zenodo's ",
       "a2d5f325f13846cbec2fd21d982b4ef4; re-download it.", call. = FALSE)
}
spgc <- readr::read_csv(opt("spgc"), show_col_types = FALSE) |>
  transmute(gutenberg_id = suppressWarnings(as.integer(sub("^PG", "", id))),
            downloads = downloads) |>
  filter(!is.na(gutenberg_id), !is.na(downloads))

catalogue <- readCatalogue(opt("catalogue"))
catalogue_sha256 <- digest::digest(opt("catalogue"), algo = "sha256", file = TRUE)

sets <- floorTestSets(catalogue, spgc, first, issued_by)
result <- floorPersistence(first, second, sets)
calibration <- result[result$set == "calibration", ]

provenance <- c(
  if (!is.na(rehearse)) "REHEARSAL on synthetic data: not the December test.",
  paste0("run_at_utc: ", format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")),
  paste0("commit: ", tryCatch(system("git rev-parse --short HEAD", intern = TRUE),
                              error = function(e) "unknown")),
  paste0("snapshots: ", first_date, " and ", second_date, " from ", snapshot_dir),
  paste0("spgc_md5: ", spgc_md5),
  paste0("catalogue_sha256: ", catalogue_sha256),
  paste0("eligible: issued by ", issued_by, ", a genre stratum; text not checked"),
  paste0("reading (registered, calibration books' point estimate): ",
         calibration$reading, " (Spearman ", round(calibration$spearman, 3), ")"),
  paste0("note: bottom_quintile is selected on the ", first_date, " count, which ",
         "narrows its range and regresses it to the mean, so its correlation ",
         "reads low by design. It is reported, not read against the thresholds; ",
         "its 'reading' column is mechanical.")
)
cat(provenance, sep = "\n")
cat("\n")
print(as.data.frame(result), digits = 3, row.names = FALSE)

out_dir <- if (is.na(rehearse)) "data-raw" else tempdir()
stem <- file.path(out_dir, paste0("december-test-", second_date))
if (is.na(rehearse) && (file.exists(paste0(stem, ".csv")) || file.exists(paste0(stem, ".txt")))) {
  stop(stem, ".csv or .txt already exists: the test is run once. Nothing was ",
       "written.", call. = FALSE)
}
readr::write_csv(result, paste0(stem, ".csv"))
writeLines(c(provenance, "", utils::capture.output(print(as.data.frame(result),
                                                         digits = 3, row.names = FALSE))),
           paste0(stem, ".txt"))
cat("\nWrote ", stem, ".csv and .txt\n", sep = "")
