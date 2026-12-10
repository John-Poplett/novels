# The noise rule's s(m) (PREREGISTRATION.md section 11, amendment of
# 2026-12-04, point 4(c)), from W: the snapshots before the wave's first
# snapshot S, normally the four grid snapshots ending at T (2027-02-05 at
# the earliest). Committed before T, as point 4 requires, so every choice
# below was fixed without sight of the windows it reads. The numbers it
# writes are filed by amendment between T and the retrieval of S, and
# section 5, step 4 then reads them through noiseFunction() and
# waveLabelRule().
#
# Choices point 4(c) left open, fixed here (R/noiseSd.R):
# * W is given, not derived: --w lists its snapshot dates in time order, as
#   point 3 settles them (consecutive grid snapshots present and agreeing by
#   SHA-256 across every copy). The script checks only that each exists.
# * Estimation books: English texts in at least one genre stratum by the
#   subject-heading map, issued at least 30 days before W's first snapshot
#   (and by 2026-12-31), present in every snapshot of W: point 4's
#   definition, with eligibility as data-raw/december-test.R applies it
#   (R/floorPersistence.R, floorTestSets()). Extractable text is not
#   checked. Zero counts are kept: a book counted 0 is observed.
# * The deciles are of all estimation books pooled, not per stratum, as
#   point 4(c) reads. Tied means merge deciles (R/noiseSd.R says how).
# * More than four windows (possible only at the 2027-05-06 cap): the first
#   floor(k / 2) are the earlier part.
# * Fewer than two windows: nothing is estimated; step 4 stays the
#   registered Poisson rule, and the report says so as a deviation.
#
#   Rscript data-raw/noise-sd.R \
#       --w=2026-11-07,2026-12-07,2027-01-06,2027-02-05 \
#       --catalogue=pg_catalog.csv.gz
#
# Writes data-raw/noise-sd-<last date of W>.csv (the decile table, to be
# filed) and .txt (the table, its provenance and its caveats), refusing to
# overwrite them. --rehearse=DIR reads snapshots from DIR, accepts a small
# catalogue and writes to a temporary directory, so the script can be
# exercised on synthetic data and never stand in for the estimate.

suppressMessages(library(dplyr))
pkgload::load_all(quiet = TRUE)

args <- commandArgs(trailingOnly = TRUE)
opt <- function(name) {
  v <- sub(paste0("^--", name, "="), "", grep(paste0("^--", name, "="), args, value = TRUE))
  if (length(v) == 1) v else NA_character_
}
rehearse <- opt("rehearse")
snapshot_dir <- if (is.na(rehearse)) "data-raw/snapshots" else rehearse

if (is.na(opt("catalogue")) || !file.exists(opt("catalogue"))) {
  stop("--catalogue= must name an existing file: a qualifying catalogue ",
       "(amendment of 2026-12-04, point 6). See the header of ",
       "data-raw/noise-sd.R.", call. = FALSE)
}
w <- if (is.na(opt("w"))) as.Date(character()) else
  as.Date(strsplit(opt("w"), ",", fixed = TRUE)[[1]], optional = TRUE)
if (!length(w) || anyNA(w) || is.unsorted(w, strictly = TRUE)) {
  stop("--w= must list W's snapshot dates, YYYY-MM-DD, comma-separated, in ",
       "time order, e.g. --w=2026-11-07,2026-12-07,2027-01-06,2027-02-05.",
       call. = FALSE)
}

snapshot <- function(date) {
  path <- file.path(snapshot_dir, format(date), "downloads.csv.gz")
  if (!file.exists(path)) {
    stop("No snapshot at ", path, ". Every snapshot of W must be here; copy ",
         "it from the collector (OPERATIONS.md) and check its SHA-256.",
         call. = FALSE)
  }
  out <- readr::read_csv(path, col_types = readr::cols(gutenberg_id = "i",
                                                       downloads = "i",
                                                       .default = "c"))
  if (anyDuplicated(out$gutenberg_id) || anyNA(out$downloads) ||
      any(out$downloads < 0)) {
    stop(path, " has a repeated book or a missing or negative count; ",
         "re-read the snapshot.", call. = FALSE)
  }
  out
}
snaps <- lapply(w, snapshot)
snapshot_sha256 <- vapply(w, function(d) digest::digest(
  file.path(snapshot_dir, format(d), "downloads.csv.gz"), algo = "sha256",
  file = TRUE), character(1))

catalogue <- if (is.na(rehearse)) readCatalogue(opt("catalogue")) else
  readCatalogue(opt("catalogue"), min_rows = 1)
catalogue_sha256 <- digest::digest(opt("catalogue"), algo = "sha256", file = TRUE)

issued_by <- min(w[1] - 30, as.Date("2026-12-31"))
no_spgc <- data.frame(gutenberg_id = integer(), downloads = integer())
eligible <- floorTestSets(catalogue, no_spgc, snaps[[1]], issued_by)$eligible
present <- Reduce(intersect, lapply(snaps, `[[`, "gutenberg_id"))
estimation <- sort(intersect(eligible, present))
counts <- vapply(snaps, function(s) {
  as.numeric(s$downloads[match(estimation, s$gutenberg_id)])
}, numeric(length(estimation)))
counts <- matrix(counts, nrow = length(estimation))

k <- length(w)
table <- if (k >= 2) noiseSdTable(counts) else NULL

caveats <- c(
  if (k < 2) paste0(
    "DEVIATION: W has ", k, " window. Point 4(c): with fewer than two, ",
    "step 4 stays the registered Poisson rule, c_hi - c_lo >= 4 * sqrt(c_lo). ",
    "Nothing is estimated and no table is filed."),
  if (k == 2) paste0(
    "Both windows serve both parts: books are put in deciles on the same ",
    "counts whose variance is measured, so the end deciles' levels sit ",
    "further from the middle than their books' own levels (regression to ",
    "the mean), and their s is read at levels it does not belong to ",
    "(point 4(c))."),
  if (k > 4) paste0(
    "W has ", k, " windows, a split point 4(c) does not name: the first ",
    floor(k / 2), " are the earlier part (data-raw/noise-sd.R)."),
  if (k >= 2) paste0(
    "s assumes a book's deviations in different windows are independent; ",
    "positive serial correlation makes the rule too lax (point 4(c)).")
)
provenance <- c(
  if (!is.na(rehearse)) "REHEARSAL on synthetic data: not the estimate of s(m).",
  paste0("run_at_utc: ", format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")),
  paste0("commit: ", tryCatch(system("git rev-parse --short HEAD", intern = TRUE),
                              error = function(e) "unknown")),
  paste0("W: ", paste(w, collapse = ", "), " from ", snapshot_dir),
  paste0("snapshot_sha256 ", format(w), ": ", snapshot_sha256),
  paste0("catalogue_sha256: ", catalogue_sha256),
  paste0("estimation books: ", length(estimation), " (English text, a genre ",
         "stratum, issued by ", issued_by, ", in every snapshot of W; text ",
         "not checked)"),
  if (k >= 2) paste0("split: earlier windows ",
                     paste(w[attr(table, "earlier")], collapse = ", "),
                     "; later windows ",
                     paste(w[attr(table, "later")], collapse = ", ")),
  caveats
)
shown <- if (is.null(table)) character() else
  utils::capture.output(print(as.data.frame(table), digits = 4, row.names = FALSE))
cat(provenance, sep = "\n")
cat("\n")
cat(shown, sep = "\n")

out_dir <- if (is.na(rehearse)) "data-raw" else tempdir()
stem <- file.path(out_dir, paste0("noise-sd-", w[k]))
if (is.na(rehearse) && (file.exists(paste0(stem, ".csv")) || file.exists(paste0(stem, ".txt")))) {
  stop(stem, ".csv or .txt already exists: s(m) is estimated once. Nothing ",
       "was written.", call. = FALSE)
}
if (!is.null(table)) readr::write_csv(table, paste0(stem, ".csv"))
writeLines(c(provenance, "", shown), paste0(stem, ".txt"))
cat("\nWrote ", stem, if (!is.null(table)) ".csv and ", ".txt\n", sep = "")
