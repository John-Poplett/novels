# The December test (PREREGISTRATION.md section 11, amendment of 2026-11-23,
# point 4): does the download counter's floor persist from one 30-day window
# to the next? Run by data-raw/december-test.R on the snapshots of 2026-11-07
# and 2026-12-07.

# Thresholds fixed in the registration, read on the calibration books.
FLOOR_NOISE_BELOW <- 0.3
FLOOR_PERSISTENT_ABOVE <- 0.7

#' Read a December-test correlation against the registered thresholds
#'
#' Below 0.3 the floor is mostly month-to-month noise; above 0.7 it is mostly
#' a persistent property of each book (what follows is fixed by the
#' amendment of 2026-12-04, point 4(d)); 0.3 to 0.7 inclusive, both. The same
#' thresholds read the lag-1 average over the pre-window windows (point 4(b)).
#'
#' @param rho Spearman correlations
#' @returns a character vector: "noise", "both" or "persistent"; NA for NA
#' @noRd
floorReading <- function(rho) {
  stopifnot("rho must be numeric" = is.numeric(rho))
  out <- ifelse(rho < FLOOR_NOISE_BELOW, "noise",
                ifelse(rho > FLOOR_PERSISTENT_ABOVE, "persistent", "both"))
  as.character(out)
}

#' The books each December-test correlation is computed on
#'
#' All three sets are English texts (`Type == "Text"`, `Language == "en"`
#' exactly, as in section 3) present in the first snapshot.
#'
#' * `calibration`: no downloads in the 2018 SPGC metadata.
#' * `eligible`: provisional wave eligibility (section 3), as far as it can be
#'   applied before the freeze: issued on or before `issued_by`, and in at
#'   least one genre stratum by the subject-heading map. Extractable text
#'   (criterion 4) is not checked.
#' * `bottom_quintile`: the eligible books at or below the 20th percentile of
#'   the first snapshot's count.
#'
#' @param catalogue from [readCatalogue()]
#' @param spgc2018 a data frame with `gutenberg_id` and `downloads` (2018)
#' @param first the first snapshot: `gutenberg_id`, `downloads`
#' @param issued_by last `Issued` date for `eligible`; both windows must be
#'   complete, so 30 days before the first snapshot
#' @param map from [subjectGenreMap()]
#' @returns a named list of integer id vectors
#' @noRd
floorTestSets <- function(catalogue, spgc2018, first, issued_by,
                          map = subjectGenreMap()) {
  needs <- function(df, cols, what) {
    missing <- setdiff(cols, names(df))
    if (length(missing)) {
      stop(what, " lacks column(s) ", paste(missing, collapse = ", "),
           ". Pass it as read by the December-test script.", call. = FALSE)
    }
  }
  needs(catalogue, c("Text#", "Type", "Issued", "Language", "Subjects"), "catalogue")
  needs(spgc2018, c("gutenberg_id", "downloads"), "spgc2018")
  needs(first, c("gutenberg_id", "downloads"), "first")
  issued_by <- as.Date(issued_by)
  stopifnot("issued_by must be a single date" =
              length(issued_by) == 1 && !is.na(issued_by))

  english <- catalogue[catalogue$Type == "Text" & catalogue$Language == "en", ]
  english_ids <- intersect(as.integer(english$`Text#`), first$gutenberg_id)

  calibration <- intersect(english_ids, spgc2018$gutenberg_id[spgc2018$downloads == 0])

  issued <- as.Date(english$Issued)
  in_stratum <- vapply(english$Subjects,
                       function(s) length(assignSubjectGenres(s, map)) > 0,
                       logical(1), USE.NAMES = FALSE)
  eligible <- intersect(
    as.integer(english$`Text#`)[!is.na(issued) & issued <= issued_by & in_stratum],
    english_ids
  )

  counts <- first$downloads[match(eligible, first$gutenberg_id)]
  bottom <- if (length(eligible)) {
    eligible[counts <= stats::quantile(counts, 0.2, names = FALSE)]
  } else integer(0)

  list(calibration = sort(calibration), eligible = sort(eligible),
       bottom_quintile = sort(bottom))
}

#' Spearman correlation of two snapshots' counts, per set of books
#'
#' Books missing from either snapshot are dropped; zero counts are kept.
#'
#' @param first,second snapshots: `gutenberg_id`, `downloads`, one row per book
#' @param sets a named list of integer id vectors, from [floorTestSets()]
#' @param n_boot bootstrap resamples for the 95% percentile interval
#' @param seed the bootstrap's seed; the caller's random state is restored
#' @returns a tibble: `set`, `n`, `spearman`, `ci_low`, `ci_high`, `reading`
#' @noRd
floorPersistence <- function(first, second, sets, n_boot = 1000L,
                             seed = 20261207L) {
  check <- function(df, what) {
    if (!all(c("gutenberg_id", "downloads") %in% names(df))) {
      stop(what, " needs columns gutenberg_id and downloads.", call. = FALSE)
    }
    if (anyDuplicated(df$gutenberg_id)) {
      stop(what, " has more than one row for a book; a snapshot has one ",
           "row per book. Check the file it was read from.", call. = FALSE)
    }
    if (anyNA(df$downloads) || any(df$downloads < 0)) {
      stop(what, " has missing or negative counts; re-read the snapshot.",
           call. = FALSE)
    }
  }
  check(first, "first")
  check(second, "second")
  stopifnot(
    "sets must be a named list" =
      is.list(sets) && length(sets) > 0 && !is.null(names(sets)) && all(nzchar(names(sets))),
    "n_boot must be a positive whole number" =
      is.numeric(n_boot) && length(n_boot) == 1 && n_boot >= 1
  )

  ids <- intersect(first$gutenberg_id, second$gutenberg_id)
  both <- data.frame(
    gutenberg_id = ids,
    x = first$downloads[match(ids, first$gutenberg_id)],
    y = second$downloads[match(ids, second$gutenberg_id)]
  )

  old_seed <- if (exists(".Random.seed", envir = globalenv())) {
    get(".Random.seed", envir = globalenv())
  }
  on.exit(if (is.null(old_seed)) {
    rm(".Random.seed", envir = globalenv())
  } else {
    assign(".Random.seed", old_seed, envir = globalenv())
  })
  set.seed(seed)

  spearman <- function(x, y) {
    if (length(x) < 3 || stats::sd(x) == 0 || stats::sd(y) == 0) return(NA_real_)
    stats::cor(x, y, method = "spearman")
  }
  rows <- lapply(names(sets), function(name) {
    d <- both[both$gutenberg_id %in% sets[[name]], ]
    rho <- spearman(d$x, d$y)
    ci <- if (is.na(rho)) c(NA_real_, NA_real_) else {
      boot <- vapply(seq_len(n_boot), function(i) {
        k <- sample.int(nrow(d), replace = TRUE)
        spearman(d$x[k], d$y[k])
      }, numeric(1))
      stats::quantile(boot, c(0.025, 0.975), na.rm = TRUE, names = FALSE)
    }
    tibble::tibble(set = name, n = nrow(d), spearman = rho,
                   ci_low = ci[1], ci_high = ci[2], reading = floorReading(rho))
  })
  dplyr::bind_rows(rows)
}
