#' The noise rule's `s(m)`, estimated from the pre-S windows
#'
#' Section 5, step 4 (as the amendment of 2026-12-04, point 4(c), replaced
#' it) needs `s(m)`: the within-book standard deviation of one window's count
#' at mean level `m`. Point 4(c) fixes how it is measured on W, the snapshots
#' before the wave's first snapshot S:
#'
#' * W's windows are split in time into an earlier and a later part. Four
#'   windows split two and two; three, one and two; two serve both parts
#'   (and the regression to the mean this invites is reported). With more
#'   than four, which W can have only at the 2027-05-06 cap, point 4(c) is
#'   silent: the earlier part is the first `floor(k / 2)` windows, the rule
#'   that gives its two named splits. With fewer than two, step 4 stays the
#'   registered Poisson rule (`s = sqrt`), reported as a deviation; this
#'   function refuses them.
#' * The estimation books are put in deciles of their mean count over the
#'   earlier part, cut at that mean's 10th, ..., 90th percentiles (type 7).
#'   A decile holds the books above its lower cut and at or below its upper
#'   one. Point 4(c) is silent on ties: many books share a low mean (0, for
#'   one), so cuts coincide, or a cut falls between two means and leaves a
#'   decile empty. Coinciding cuts are counted once and an empty decile is
#'   merged into the one above it (the top one into the one below), so the
#'   table can have fewer than ten rows, each holding at least one book.
#' * A decile's `s` is the square root of its books' mean sample variance
#'   over the later part (with two later windows, `mean((x3 - x4)^2 / 2)`).
#'
#' Beside each `s` is `poisson`, the square root of the decile's mean count
#' over the later part: what `s` would be if counts were Poisson, the
#' registered rule's assumption.
#'
#' @param counts a numeric matrix, one row per estimation book and one
#'   column per window of W in time order, no `NA`, every count `>= 0`
#' @returns a tibble, one row per decile: `decile`, `lower` (exclusive;
#'   `-Inf` for the first), `upper` (inclusive; `Inf` for the last),
#'   `books`, `mean_earlier`, `s`, `poisson`. Attributes `windows`,
#'   `earlier` and `later` record the split.
#' @noRd
noiseSdTable <- function(counts) {
  if (!is.matrix(counts) || !is.numeric(counts) || anyNA(counts) ||
      any(!is.finite(counts)) || any(counts < 0)) {
    stop("counts must be a numeric matrix of finite counts >= 0, one row ",
         "per book and one column per window of W.", call. = FALSE)
  }
  k <- ncol(counts)
  if (k < 2) {
    stop("W has ", k, " window(s). With fewer than two, point 4(c) keeps ",
         "the registered Poisson rule (s = sqrt), reported as a deviation; ",
         "there is nothing to estimate.", call. = FALSE)
  }
  if (nrow(counts) < 10) {
    stop("counts has ", nrow(counts), " books; deciles need at least 10. ",
         "Check the estimation books were selected.", call. = FALSE)
  }
  split <- noiseSplit(k)
  earlier <- rowMeans(counts[, split$earlier, drop = FALSE])
  later <- counts[, split$later, drop = FALSE]
  variance <- apply(later, 1, stats::var)

  cuts <- unique(stats::quantile(earlier, seq(0.1, 0.9, by = 0.1),
                                 names = FALSE, type = 7))
  repeat {
    bounds <- c(-Inf, cuts, Inf)
    group <- findInterval(earlier, bounds, left.open = TRUE)
    books <- tabulate(group, nbins = length(bounds) - 1)
    empty <- which(books == 0)
    if (!length(empty)) break
    # Merge an empty decile into the one above by dropping its upper cut;
    # the top one, into the one below by dropping its lower cut.
    drop <- if (empty[1] <= length(cuts)) empty[1] else empty[1] - 1
    cuts <- cuts[-drop]
  }
  bounds <- c(-Inf, cuts, Inf)
  rows <- seq_len(length(bounds) - 1)
  out <- tibble::tibble(
    decile = rows,
    lower = bounds[rows],
    upper = bounds[rows + 1],
    books = books,
    mean_earlier = vapply(rows, function(d) mean(earlier[group == d]), numeric(1)),
    s = vapply(rows, function(d) sqrt(mean(variance[group == d])), numeric(1)),
    poisson = vapply(rows, function(d) sqrt(mean(later[group == d, ])), numeric(1))
  )
  structure(out, windows = k, earlier = split$earlier, later = split$later)
}

#' Which windows of W estimate the deciles and which the variance
#'
#' @param k the number of windows in W, at least 2
#' @returns a list of column indices: `earlier`, `later`
#' @noRd
noiseSplit <- function(k) {
  stopifnot("k must be a single whole number, at least 2" =
              is.numeric(k) && length(k) == 1 && k >= 2 && k == round(k))
  if (k == 2) {
    return(list(earlier = 1:2, later = 1:2))
  }
  n_earlier <- floor(k / 2)
  list(earlier = seq_len(n_earlier), later = seq(n_earlier + 1, k))
}

#' The filed `s(m)` as a function, for [waveLabelRule()]
#'
#' Reads `s` at the decile containing `m`: the first whose `upper` is at or
#' above `m`. A level beyond the last row's `upper`, or at or below the
#' first's `lower`, reads the end decile (point 4(c)).
#'
#' @param table the decile table as filed: columns `upper` and `s`, as
#'   [noiseSdTable()] returns it or as read back from its CSV
#' @returns a function of one number `m` returning `s(m)`
#' @noRd
noiseFunction <- function(table) {
  ok <- is.data.frame(table) && all(c("upper", "s") %in% names(table)) &&
    nrow(table) >= 1 && is.numeric(table$upper) && is.numeric(table$s) &&
    !anyNA(table$upper) && !is.unsorted(table$upper, strictly = TRUE) &&
    all(is.finite(table$s)) && all(table$s >= 0)
  if (!ok) {
    stop("table must have columns upper (strictly increasing) and s ",
         "(finite, >= 0), one row per decile, as noiseSdTable() writes ",
         "them.", call. = FALSE)
  }
  upper <- table$upper
  s <- table$s
  function(m) {
    if (!is.numeric(m) || length(m) != 1 || is.na(m)) {
      stop("s(m) reads one level m at a time.", call. = FALSE)
    }
    s[min(findInterval(m, upper, left.open = TRUE) + 1, length(s))]
  }
}
