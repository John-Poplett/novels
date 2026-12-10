# Fixtures: on 1:500 the cuts' gaps are 299.4 at 20/80, 399.2 at 10/90 and
# 449.1 at 5/95. With a constant s(m) = k, step 4 needs a gap of
# 4 * sqrt(25) * k = 20 * k, so k picks the width.
counts <- as.numeric(1:500)
constant <- function(k) function(m) k

test_that("waveLabelRule keeps 20/80 when step 4 passes, as bandRule cuts it", {
  got <- waveLabelRule(sqrt)(counts)
  expect_equal(attr(got, "band"), "20/80")
  expect_true(is.na(attr(got, "failed")))
  expect_equal(as.vector(got), as.vector(bandRule(0.2, 0.8)(counts)))
  expect_equal(attr(got, "cuts"), attr(bandRule(0.2, 0.8)(counts), "cuts"))
})

test_that("step 4 widens to 10/90, then 5/95, then labels nothing", {
  expect_equal(attr(waveLabelRule(constant(17))(counts), "band"), "10/90")
  # 500 books at 5/95 are 25 per class: step 5 fails unless relaxed.
  expect_equal(attr(waveLabelRule(constant(21))(counts), "failed"),
               "step 5 at 5/95")
  at5 <- waveLabelRule(constant(21), min_class = 25L)(counts)
  expect_equal(attr(at5, "band"), "5/95")
  expect_equal(sum(at5 == 0, na.rm = TRUE), 25)
  none <- waveLabelRule(constant(25))(counts)
  expect_true(all(is.na(none)))
  expect_equal(attr(none, "band"), "none")
  expect_equal(attr(none, "failed"), "step 4 at 5/95")
  expect_equal(attr(none, "cuts"), attr(bandRule(0.05, 0.95)(counts), "cuts"))
})

test_that("step 4 reads s at the lower cut's one-window level", {
  seen <- NULL
  recording <- function(m) {
    seen <<- c(seen, m)
    sqrt(m)
  }
  waveLabelRule(recording)(counts)
  expect_equal(seen, quantile(counts, 0.2, names = FALSE) / 25)
  # With s = sqrt it is the registered 4 * sqrt(c_lo). Scaling 1:500 by a
  # gives a gap of 299.4 * a against 4 * sqrt(100.8 * a), equal at
  # a = 16 * 100.8 / 299.4^2 = 0.01799: just below, 20/80 fails.
  expect_equal(attr(waveLabelRule(sqrt)(counts * 0.0179), "band"), "10/90")
  expect_equal(attr(waveLabelRule(sqrt)(counts * 0.0181), "band"), "20/80")
})

test_that("books with no downloads are never labelled, and count against step 5", {
  some <- c(rep(0, 10), as.numeric(1:490))
  got <- waveLabelRule(sqrt)(some)
  expect_true(all(is.na(got[some == 0])))
  expect_equal(sum(got == 0, na.rm = TRUE), 90)
  many <- c(rep(0, 60), as.numeric(1:440))
  short <- waveLabelRule(sqrt)(many)
  expect_true(all(is.na(short)))
  expect_equal(attr(short, "failed"), "step 5 at 20/80")
  expect_equal(attr(short, "band"), "none")
})

test_that("step 5 needs min_class books in each class", {
  small <- as.numeric(1:200)
  expect_equal(attr(waveLabelRule(sqrt)(small), "failed"), "step 5 at 20/80")
  expect_equal(attr(waveLabelRule(sqrt, min_class = 40L)(small), "band"), "20/80")
  # Ties at the cuts add books to a class: 200 books untied give 40 per
  # class, but a block of 55 on each cut lifts both to 55.
  tied <- c(rep(1, 55), as.numeric(2:91), rep(100, 55))
  got <- waveLabelRule(sqrt)(tied)
  expect_equal(attr(got, "band"), "20/80")
  expect_equal(c(sum(got == 0, na.rm = TRUE), sum(got == 1, na.rm = TRUE)),
               c(55, 55))
})

test_that("auditStability reads the wave rule's width and failures", {
  # Untied and far from both limits: the audit is the reference rate.
  safe <- auditStability(counts, waveLabelRule(sqrt), reps = 50L, seed = 3L)
  expect_equal(safe$base_band, "20/80")
  expect_equal(safe$band_shares, c("20/80" = 1))
  expect_equal(safe$n_empty_flip, 0)
  expect_equal(safe$mean_move,
               referenceMoveRate(500, 0.2, 0.8, reps = 50L, seed = 3L)$mean_move)
  # 260 books, two with no downloads: the failure class is exactly 50
  # labelled books, at the step-5 limit, so some resamples label nothing,
  # and those stay out of the move rate.
  edge <- c(0, 0, as.numeric(1:258))
  near <- auditStability(edge, waveLabelRule(sqrt), reps = 200L, seed = 3L)
  expect_gt(near$n_empty_flip, 0)
  expect_equal(near$band_shares[["none"]], near$n_empty_flip / 200)
  expect_lt(near$mean_move, 0.5)
})

test_that("waveLabelRule rejects what it cannot use", {
  expect_error(waveLabelRule(2), "noise function")
  expect_error(waveLabelRule(sqrt, windows = 0), "whole numbers")
  expect_error(waveLabelRule(sqrt, min_class = 2.5), "whole numbers")
  rule <- waveLabelRule(sqrt)
  expect_error(rule(c(1, NA, 3)), "finite counts")
  expect_error(rule(c(1, -1, 3)), "finite counts")
  expect_error(rule(numeric()), "finite counts")
  expect_error(waveLabelRule(function(m) NA_real_)(counts), "one finite number")
  expect_error(waveLabelRule(function(m) c(1, 2))(counts), "one finite number")
})
