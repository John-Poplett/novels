test_that("labelSwapRate counts reversed classes among books labelled in both", {
  expect_equal(labelSwapRate(c(0, 1), c(1, 0)), 1)
  expect_equal(labelSwapRate(c(0, 1, NA, 1), c(1, 1, 0, NA)), 0.5)
  expect_true(is.na(labelSwapRate(c(0, NA), c(NA, 1))))
})

test_that("labelMoveRate counts a move between a class and the band", {
  # Regression for review/005 F9.4: the audit dropped every pair with an NA,
  # so the first book (failure -> band) was invisible.
  expect_equal(labelMoveRate(c(0, NA, 1), c(NA, NA, 1)), 0.5)
  expect_equal(labelMoveRate(c(NA, 1), c(0, 1)), 0.5)
  # A swap is not a move, and band-to-band books are in neither denominator.
  expect_equal(labelMoveRate(c(0, 1, NA), c(1, 1, NA)), 0)
  expect_true(is.na(labelMoveRate(c(NA, NA), c(NA, NA))))
})

test_that("the change rates reject mismatched or malformed labels", {
  expect_error(labelSwapRate(c(0, 1), c(0, 1, 1)), "same books")
  expect_error(labelMoveRate(c(0, 2), c(0, 1)), "0, 1 or NA")
  expect_error(labelSwapRate("a", 0), "0, 1 or NA")
})

counts <- c(3, 8, 15, 21, 30, 44, 52, 67, 80, 95, 120, 150, 200, 260, 400,
            550, 700, 900, 1200, 2000)
medianRule <- function(x) as.integer(x > stats::median(x))
quartileRule <- bandRule(0.25, 0.75)
oldRates <- function(rule, reps, seed) {
  set.seed(seed)
  base <- rule(counts)
  vapply(seq_len(reps), function(i) {
    idx <- sample.int(length(counts), replace = TRUE)
    mean(rule(counts[idx]) != base[idx], na.rm = TRUE)
  }, numeric(1))
}

test_that("auditStability's flip rate is the rate it always gave", {
  # The gate's number is unchanged for a median split and for a band rule.
  got <- auditStability(counts, medianRule, reps = 50L, seed = 7L)
  expect_equal(got$mean_flip, mean(oldRates(medianRule, 50L, 7L)))
  expect_equal(got$mean_move, 0)
  expect_equal(got$base_success_rate, 0.5)
  expect_equal(got$base_band_share, 0)
  banded <- auditStability(counts, quartileRule, reps = 50L, seed = 7L)
  expect_equal(banded$mean_flip, mean(oldRates(quartileRule, 50L, 7L)))
})

test_that("auditStability with a band reports its moves and rates, not NA", {
  # Regression: base_success_rate was mean(base == 1), NA with any band, and
  # moves into and out of the band were not reported.
  got <- auditStability(counts, quartileRule, reps = 50L, seed = 7L)
  expect_equal(got$base_success_rate, 0.5)
  expect_equal(got$base_band_share, 0.5)
  expect_gt(got$mean_move, 0)
  expect_lte(got$p95_move, 1)
})

test_that("auditStability fails fast on bad input", {
  expect_error(auditStability(c(1, NA), medianRule), "without NA")
  expect_error(auditStability(counts, "median"), "must be a function")
  expect_error(auditStability(counts, function(x) 1:3), "labels")
  expect_error(auditStability(counts, function(x) rep(NA_integer_, length(x))),
               "labels no book")
})

test_that("auditStability counts the resamples a rule leaves unlabelled", {
  # Regression for review/006 F3: resamples with an empty denominator were
  # dropped from the summaries without a count, so a rule that collapsed on
  # most resamples reported a swap rate of 0.
  calls <- 0
  collapsing <- function(x) {
    calls <<- calls + 1
    if (calls == 1 || calls %% 10 == 0) quartileRule(x) else rep(NA_integer_, length(x))
  }
  got <- auditStability(counts, collapsing, reps = 50L, seed = 7L)
  expect_equal(got$n_empty_flip, 45)
  expect_equal(got$n_empty_move, 0)
  # Regression: the empty resamples' move rate of 1 entered mean_move.
  labelled <- auditStability(counts, quartileRule, reps = 50L, seed = 7L)
  expect_lt(got$mean_move, 0.5)
  expect_lt(abs(got$mean_move - labelled$mean_move), 0.25)
  calls <- 0
  never <- function(x) {
    calls <<- calls + 1
    if (calls == 1) quartileRule(x) else rep(NA_integer_, length(x))
  }
  none <- auditStability(counts, never, reps = 20L, seed = 7L)
  expect_equal(none$n_empty_flip, 20)
  expect_true(is.nan(none$mean_flip))
  expect_true(is.nan(none$mean_move))
  healthy <- auditStability(counts, quartileRule, reps = 50L, seed = 7L)
  expect_equal(healthy$n_empty_flip, 0)
})

test_that("bandRule labels the cuts themselves and leaves the middle unlabelled", {
  rule <- bandRule(0.2, 0.8)
  x <- c(1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11)  # type 7: cuts at 3 and 9
  expect_equal(as.vector(rule(x)), c(0, 0, 0, NA, NA, NA, NA, NA, 1, 1, 1))
  expect_equal(attr(rule(x), "band"), "20/80")
  expect_equal(attr(rule(x), "cuts"), c(3, 9))
  tied <- c(1, 2, 2, 2, 2, 3, 4, 5, 6, 7, 8)  # lower cut 2, tied four ways
  expect_equal(rule(tied)[1:5], rep(0L, 5))
  expect_true(is.na(rule(tied)[6]))
})

test_that("bandRule rejects percentiles out of order or out of range", {
  expect_error(bandRule(0.8, 0.2), "0 < lower < upper < 1")
  expect_error(bandRule(0, 0.8), "0 < lower < upper < 1")
  expect_error(bandRule(c(0.1, 0.2), 0.8), "single proportions")
})

test_that("referenceMoveRate depends on ranks only, not on the counts", {
  # Untied counts in any order of magnitude give the reference rate exactly.
  ref <- referenceMoveRate(200, 0.2, 0.8, reps = 100L, seed = 3L)
  skewed <- auditStability(exp(seq(0, 12, length.out = 200)), bandRule(0.2, 0.8),
                           reps = 100L, seed = 3L)
  expect_equal(ref$mean_move, skewed$mean_move)
  expect_equal(ref$p95_move, skewed$p95_move)
  expect_gt(ref$mean_move, 0)
})

test_that("referenceMoveRate shrinks as the stratum grows", {
  small <- referenceMoveRate(100, 0.2, 0.8, reps = 200L)
  large <- referenceMoveRate(2000, 0.2, 0.8, reps = 200L)
  expect_lt(large$mean_move, small$mean_move)
})

test_that("referenceMoveRate rejects a malformed size", {
  expect_error(referenceMoveRate(1, 0.2, 0.8), "whole number")
  expect_error(referenceMoveRate(10.5, 0.2, 0.8), "whole number")
  expect_error(referenceMoveRate(c(10, 20), 0.2, 0.8), "whole number")
})

test_that("auditStability reports band widths and the same-width move rate", {
  # Regression for review/006 G2: with a rule that widens, the move rate
  # mixed the cuts' wobble with the width's; the same-width rate separates
  # them, and the shares say how often each width was chosen.
  same <- auditStability(counts, bandRule(0.2, 0.8), reps = 50L, seed = 7L)
  expect_equal(same$base_band, "20/80")
  expect_equal(same$band_shares, c("20/80" = 1))
  expect_equal(same$n_same_width, 50)
  expect_equal(same$mean_move_same_width, same$mean_move)
  calls <- 0
  widening <- function(x) {
    calls <<- calls + 1
    rule <- if (calls == 1 || calls %% 4 != 0) bandRule(0.2, 0.8) else bandRule(0.1, 0.9)
    rule(x)
  }
  mixed <- auditStability(counts, widening, reps = 40L, seed = 7L)
  expect_equal(mixed$band_shares, c("10/90" = 0.25, "20/80" = 0.75))
  expect_equal(mixed$n_same_width, 30)
  expect_lt(mixed$mean_move_same_width, mixed$mean_move)
})

test_that("auditStability leaves width and cut outputs NA for a plain rule", {
  plain <- auditStability(counts, medianRule, reps = 20L, seed = 7L)
  expect_true(is.na(plain$base_band))
  expect_true(is.na(plain$band_shares))
  expect_true(is.na(plain$mean_move_same_width))
  expect_true(is.na(plain$base_at_cut))
  expect_true(is.na(plain$base_tied_at_cut))
})

test_that("auditStability counts the books sitting exactly on a cut", {
  # review/006 G5: these are the books whose label depends on the cuts
  # being inclusive.
  tied <- c(1, 2, 2, 2, 2, 3, 4, 5, 6, 7, 8)   # 20/80 cuts at 2 and 6
  got <- auditStability(tied, bandRule(0.2, 0.8), reps = 20L, seed = 7L)
  expect_equal(got$base_at_cut, 5)
  expect_equal(got$base_tied_at_cut, 4)              # the 2s; the 6 is alone
  # Untied, a cut falls between two counts unless (n - 1) * p is whole:
  # then type 7 puts it on a count, and that one book is on the cut.
  between <- auditStability(counts, bandRule(0.2, 0.8), reps = 20L)
  expect_equal(between$base_at_cut, 0)               # n = 20: 3.8 and 15.2
  on <- auditStability(c(1.5, counts), bandRule(0.2, 0.8), reps = 20L)
  expect_equal(on$base_at_cut, 2)                    # n = 21: 4 and 16
  expect_equal(on$base_tied_at_cut, 0)               # one book each: no tie
})
