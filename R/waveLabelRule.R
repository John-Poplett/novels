#' The wave's label rule, as section 5 of PREREGISTRATION.md builds it
#'
#' Labels one stratum's eligible books from their 25-window download counts
#' (section 5, step 1), re-deriving steps 3, 4, 5 and 7 and section 9's
#' exclusion of books with no downloads. This is the rule the stability
#' audit re-runs on every resample (amendment of 2026-12-09, points 3 and
#' 6); step 6, the author cap, is not part of it.
#'
#' The rule works on counts, not on `share_per_million`. Every eligible book
#' is on the platform for the whole window (section 3), so each book's share
#' is its count times the same constant, `1e6` over the site total (step
#' 2). Percentiles (type 7) scale with it, so the labels are the same, and
#' the cuts are already what step 4 reads: 25-window counts.
#'
#' 1. **Step 3:** cut at the 20th and 80th percentiles with [bandRule()]:
#'    type 7, inclusive cuts.
#' 2. **Step 4:** keep the width if
#'    `c_hi - c_lo >= 4 * sqrt(windows) * s(c_lo / windows)`, the rule of
#'    the amendment of 2026-12-04, point 4(c); otherwise widen to the
#'    10th/90th, then the 5th/95th. If none passes, label nothing.
#' 3. **Section 9:** no book with 0 downloads enters the labelled set.
#' 4. **Step 5:** if either class then has fewer than `min_class` books,
#'    label nothing.
#' 5. **Step 7:** books between the cuts are unlabelled.
#'
#' @param s the filed noise function `s(m)`: the within-book standard
#'   deviation of one window's count at mean level `m`, a function of a
#'   single number returning a single finite number `>= 0`. With
#'   `s = sqrt` (Poisson counting), step 4 is the registered
#'   `c_hi - c_lo >= 4 * sqrt(c_lo)`.
#' @param windows the number of snapshots in the window, 25 (section 2)
#' @param min_class the books per class step 5 needs, 50
#' @returns a function of a stratum's count vector returning 0 (failure),
#'   1 (success) or `NA` (unlabelled) per book, with the attributes
#'   [auditStability()] reads: `band`, the width step 4 chose (`"20/80"`,
#'   `"10/90"`, `"5/95"`), or `"none"` when the rule labels nothing; and
#'   `cuts`, the two cuts at that width (at 5th/95th when step 4 fails).
#'   Also `failed`: `NA`, or which step left the stratum unlabelled and at
#'   what width, `"step 4 at 5/95"` or e.g. `"step 5 at 10/90"`, for the
#'   report section 5 asks for.
#' @noRd
waveLabelRule <- function(s, windows = 25L, min_class = 50L) {
  if (!is.function(s)) {
    stop("s must be the filed noise function s(m), e.g. sqrt for Poisson ",
         "counting.", call. = FALSE)
  }
  isCount <- function(x) {
    is.numeric(x) && length(x) == 1 && !is.na(x) && x >= 1 && x == round(x)
  }
  if (!isCount(windows) || !isCount(min_class)) {
    stop("windows and min_class must be single whole numbers, at least 1 ",
         "(the registration's are 25 and 50).", call. = FALSE)
  }
  widths <- list(c(0.20, 0.80), c(0.10, 0.90), c(0.05, 0.95))
  separated <- function(cuts) {
    noise <- s(cuts[1] / windows)
    if (!is.numeric(noise) || length(noise) != 1 || !is.finite(noise) ||
        noise < 0) {
      stop("s(", format(cuts[1] / windows), ") returned ", format(noise),
           "; s must return one finite number >= 0 for any level, ",
           "including 0 and levels beyond the filed deciles.", call. = FALSE)
    }
    cuts[2] - cuts[1] >= 4 * sqrt(windows) * noise
  }
  nothing <- function(n, cuts, why) {
    structure(rep(NA_integer_, n), band = "none", cuts = cuts, failed = why)
  }
  function(x) {
    if (!is.numeric(x) || length(x) == 0 || anyNA(x) || any(!is.finite(x)) ||
        any(x < 0)) {
      stop("counts must be a non-empty numeric vector of finite counts ",
           ">= 0, one per eligible book of the stratum.", call. = FALSE)
    }
    for (w in widths) {
      labels <- bandRule(w[1], w[2])(x)
      if (separated(attr(labels, "cuts"))) break
      labels <- NULL
    }
    if (is.null(labels)) {
      cuts <- attr(bandRule(0.05, 0.95)(x), "cuts")
      return(nothing(length(x), cuts, "step 4 at 5/95"))
    }
    cuts <- attr(labels, "cuts")
    band <- attr(labels, "band")
    labels <- as.vector(labels)
    labels[x == 0] <- NA_integer_
    if (sum(labels == 0L, na.rm = TRUE) < min_class ||
        sum(labels == 1L, na.rm = TRUE) < min_class) {
      return(nothing(length(x), cuts, paste("step 5 at", band)))
    }
    structure(labels, band = band, cuts = cuts, failed = NA_character_)
  }
}
