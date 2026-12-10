#' How labels change between two labellings of the same books
#'
#' A label rule with a band (section 5, step 7 of PREREGISTRATION.md) has
#' three outcomes: failure (0), success (1) and unlabelled (`NA`), so a book
#' can change in two ways, measured separately:
#'
#' * `labelSwapRate()`: the share of the books labelled in both whose class
#'   is reversed. This is the flip rate the stability gate (section 9) holds
#'   to 2%, the rate the 2% was set on: with a median split, which has no
#'   band, it is the only way a label can change.
#' * `labelMoveRate()`: the share of the books labelled in at least one
#'   whose label is in one and the band in the other. Reported beside the
#'   gate, with no pass mark. A book in the band both times is not a
#'   decision the rule made twice, so it is in neither denominator.
#'
#' Before review/005 (F9.4) the audit reported only swaps and dropped every
#' pair with an `NA` without saying so, so moves into and out of the band
#' were invisible. On the 2013 counts with a 20th/80th band, swaps are 0% and
#' moves about 7% (2026-12-06).
#'
#' @param base,resampled labels of the same books in the same order: 0, 1 or
#'   `NA`
#' @returns a single number in \[0, 1\], or `NA` when its denominator is
#'   empty
#' @name labelChangeRates
#' @noRd
NULL

#' @rdname labelChangeRates
#' @noRd
labelSwapRate <- function(base, resampled) {
  checkLabelPair(base, resampled)
  both <- !is.na(base) & !is.na(resampled)
  if (!any(both)) {
    return(NA_real_)
  }
  mean(base[both] != resampled[both])
}

#' @rdname labelChangeRates
#' @noRd
labelMoveRate <- function(base, resampled) {
  checkLabelPair(base, resampled)
  either <- !(is.na(base) & is.na(resampled))
  if (!any(either)) {
    return(NA_real_)
  }
  mean(xor(is.na(base), is.na(resampled))[either])
}

#' Stability of a label rule under resampling the corpus
#'
#' The label audit's second test (section 9's stability gate): draw the
#' corpus with replacement, re-derive the rule on the draw (a fixed threshold
#' applied to a different corpus is not the same rule), and compare each
#' drawn book's label with its label on the full corpus. Books are compared
#' by identity, not position: the resampled label for book `idx[j]` is
#' compared with that book's base label.
#'
#' @param downloads the counts the rule is applied to, numeric, no `NA`
#' @param rule a function of the count vector returning one label per count:
#'   0, 1 or `NA` (the band). It may attach two attributes, as [bandRule()]
#'   does: `band`, a name for the band width it chose (`"20/80"`, or
#'   `"none"` when it labels nothing), and `cuts`, the two cut values.
#' @param reps number of resamples
#' @param seed seed for the resamples
#' @returns a list: `base_success_rate` (share of the labelled books that are
#'   successes), `base_band_share` (share of all books in the band, on the
#'   full set); the mean, SD and 95th percentile over resamples of the swap
#'   rate (`*_flip`) and of the move rate (`*_move`); `n_empty_flip` and
#'   `n_empty_move`, the resamples whose denominator was empty (for the swap
#'   rate, a resample labelling no book that the full set labels); and
#'   `reps`. **The mean, SD and 95th percentile of both rates are over the
#'   resamples non-empty for the swap rate only** (the amendment of
#'   2026-12-09, point 4), so a caller must read `n_empty_flip` first: a
#'   rule that collapses on most resamples would otherwise report a swap
#'   rate of 0 (review/006, F3 and G3), and its empty resamples, each a
#'   move rate of 1, would swamp the move rate.
#'
#'   When the rule reports its band width, also: `base_band`, the width
#'   chosen on the full set; `band_shares`, the share of resamples choosing
#'   each width; and `mean_move_same_width` with `n_same_width`, the move
#'   rate over the resamples that chose the full set's width, which is what
#'   [referenceMoveRate()] at that width is the yardstick for (review/006,
#'   G2). Otherwise these are `NA`. When it reports its cuts, `base_at_cut`
#'   is the number of books whose count equals a cut on the full set: the
#'   books whose label depends on the cuts being inclusive (G5). It can be
#'   above 0 without ties: when `(n - 1) * p` is a whole number, type 7 puts
#'   the cut on a count, one book's. `base_tied_at_cut` counts only the
#'   books on a **tied** cut, one that two or more books sit on: those are
#'   the blocks the inclusive convention moves together, and the case in
#'   which the amendment reports a stratum both ways.
#' @noRd
auditStability <- function(downloads, rule, reps = 1000L, seed = 1L) {
  if (!is.numeric(downloads) || anyNA(downloads) || length(downloads) == 0) {
    stop("downloads must be a non-empty numeric vector without NA.",
         call. = FALSE)
  }
  if (!is.function(rule)) {
    stop("rule must be a function of the count vector returning 0, 1 or NA.",
         call. = FALSE)
  }
  base <- rule(downloads)
  checkLabels(base, "rule(downloads)", length(downloads))
  if (all(is.na(base))) {
    stop("the rule labels no book: every count fell in its band.",
         call. = FALSE)
  }
  bandOf <- function(labels) {
    band <- attr(labels, "band")
    if (is.null(band)) NA_character_ else as.character(band)
  }
  set.seed(seed)
  draws <- lapply(seq_len(reps), function(i) {
    idx <- sample.int(length(downloads), replace = TRUE)
    drawn <- rule(downloads[idx])
    checkLabels(drawn, "rule() on a resample", length(idx))
    list(flip = labelSwapRate(base[idx], drawn),
         move = labelMoveRate(base[idx], drawn),
         band = bandOf(drawn))
  })
  rates <- rbind(flip = vapply(draws, `[[`, numeric(1), "flip"),
                 move = vapply(draws, `[[`, numeric(1), "move"))
  n_empty_move <- sum(is.na(rates["move", ]))
  # An empty resample labels no book the full set labels, so every labelled
  # book "moves" and its move rate is 1. The amendment of 2026-12-09
  # (point 4) summarises over the non-empty resamples only.
  rates["move", is.na(rates["flip", ])] <- NA_real_
  bands <- vapply(draws, `[[`, character(1), "band")
  base_band <- bandOf(base)
  same <- !is.na(bands) & !is.na(base_band) & bands == base_band
  cuts <- attr(base, "cuts")
  summarise <- function(x) {
    c(mean = mean(x, na.rm = TRUE), sd = stats::sd(x, na.rm = TRUE),
      p95 = stats::quantile(x, 0.95, names = FALSE, na.rm = TRUE))
  }
  flip <- summarise(rates["flip", ])
  move <- summarise(rates["move", ])
  list(
    base_success_rate = mean(base == 1, na.rm = TRUE),
    base_band_share = mean(is.na(base)),
    mean_flip = flip[["mean"]], sd_flip = flip[["sd"]], p95_flip = flip[["p95"]],
    mean_move = move[["mean"]], sd_move = move[["sd"]], p95_move = move[["p95"]],
    n_empty_flip = sum(is.na(rates["flip", ])),
    n_empty_move = n_empty_move,
    base_band = base_band,
    band_shares = if (anyNA(bands)) NA else c(table(bands)) / reps,
    mean_move_same_width = if (any(same)) mean(rates["move", same], na.rm = TRUE) else NA_real_,
    n_same_width = sum(same),
    base_at_cut = if (is.null(cuts)) NA_integer_ else sum(downloads %in% cuts),
    base_tied_at_cut = if (is.null(cuts)) NA_integer_ else {
      on <- vapply(unique(cuts), function(cut) sum(downloads == cut), integer(1))
      sum(on[on >= 2])
    },
    reps = reps
  )
}

#' A percentile band rule, as section 5 of PREREGISTRATION.md cuts it
#'
#' Cuts at the `lower` and `upper` percentiles of the counts, by R's default
#' estimator (`stats::quantile()`, type 7). A count at or below the lower cut
#' is a failure (0), at or above the upper cut a success (1), and anything
#' between is the unlabelled band (`NA`): the cuts themselves are labelled.
#'
#' @param lower,upper the percentiles, as proportions, `0 < lower < upper < 1`
#' @returns a function of a numeric count vector returning 0, 1 or `NA` per
#'   count, with attributes `band` (e.g. `"20/80"`) and `cuts`, which
#'   [auditStability()] reads
#' @noRd
bandRule <- function(lower, upper) {
  if (!is.numeric(lower) || !is.numeric(upper) || length(lower) != 1 ||
      length(upper) != 1 || !(0 < lower && lower < upper && upper < 1)) {
    stop("lower and upper must be single proportions with ",
         "0 < lower < upper < 1, e.g. 0.2 and 0.8.", call. = FALSE)
  }
  band <- sprintf("%g/%g", 100 * lower, 100 * upper)
  function(x) {
    q <- stats::quantile(x, c(lower, upper), names = FALSE, type = 7)
    out <- ifelse(x <= q[1], 0L, ifelse(x >= q[2], 1L, NA_integer_))
    structure(out, band = band, cuts = q)
  }
}

#' The move rate a band rule shows on untied counts
#'
#' Without ties, [bandRule()] depends on the counts only through their
#' ranks, so its bootstrap move rate is a function of the number of books
#' and the percentiles alone: running it on `1:n` gives the rate any untied
#' stratum of that size would show. It reads no data, so it can be fixed
#' before any count exists, and set beside a stratum's own move rate:
#' above it, ties or a wobbling band width unsettle the label more than
#' resampling alone (review/006, F4). On 756 books, 5.5% at the 20th/80th
#' percentiles and 8.2% at the 10th/90th; on 5,000, 2.2% and 3.3%.
#'
#' @param n number of books
#' @inheritParams bandRule
#' @param reps,seed as [auditStability()]
#' @returns a list: the reference `mean_move` and `p95_move`
#' @noRd
referenceMoveRate <- function(n, lower, upper, reps = 1000L, seed = 1L) {
  if (!is.numeric(n) || length(n) != 1 || n < 2 || n != round(n)) {
    stop("n must be a single whole number of books, at least 2.",
         call. = FALSE)
  }
  got <- auditStability(as.numeric(seq_len(n)), bandRule(lower, upper),
                        reps = reps, seed = seed)
  list(mean_move = got$mean_move, p95_move = got$p95_move)
}

checkLabelPair <- function(base, resampled) {
  checkLabels(base, "base")
  checkLabels(resampled, "resampled")
  if (length(base) != length(resampled)) {
    stop("base and resampled must label the same books: lengths ",
         length(base), " and ", length(resampled), ".", call. = FALSE)
  }
  invisible(NULL)
}

checkLabels <- function(x, what, n = length(x)) {
  ok <- (is.numeric(x) || is.logical(x)) && length(x) == n &&
    all(x[!is.na(x)] %in% c(0, 1))
  if (!ok) {
    stop(what, " must be ", n, " labels, each 0, 1 or NA. Check the rule ",
         "returns one label per count.", call. = FALSE)
  }
  invisible(x)
}
