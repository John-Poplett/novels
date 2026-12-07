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
bandRule <- function(x) {
  q <- stats::quantile(x, c(0.25, 0.75), names = FALSE)
  ifelse(x <= q[1], 0L, ifelse(x >= q[2], 1L, NA_integer_))
}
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
  banded <- auditStability(counts, bandRule, reps = 50L, seed = 7L)
  expect_equal(banded$mean_flip, mean(oldRates(bandRule, 50L, 7L)))
})

test_that("auditStability with a band reports its moves and rates, not NA", {
  # Regression: base_success_rate was mean(base == 1), NA with any band, and
  # moves into and out of the band were not reported.
  got <- auditStability(counts, bandRule, reps = 50L, seed = 7L)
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
