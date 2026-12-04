context('The December test: does the counter floor persist from one window to the next?')

test_that("the reading follows the registered thresholds, edges included", {
  expect_identical(novels:::floorReading(c(0.29, 0.3, 0.5, 0.7, 0.71)),
                   c("noise", "both", "both", "both", "persistent"))
  expect_identical(novels:::floorReading(NA_real_), NA_character_)
  expect_error(novels:::floorReading("0.5"), "numeric")
})

catalogue <- tibble::tibble(
  `Text#` = as.character(1:7),
  Type = c("Text", "Text", "Text", "Sound", "Text", "Text", "Text"),
  Issued = c("2001-01-01", "2001-01-01", "2026-10-20", "2001-01-01",
             "2001-01-01", "2001-01-01", "2001-01-01"),
  Language = c("en", "en", "en", "en", "fr", "en; fr", "en"),
  Subjects = c("Love stories", "Love stories", "Love stories", "Love stories",
               "Love stories", "Love stories", "Cooking")
)
spgc <- tibble::tibble(gutenberg_id = 1:7, downloads = c(0, 5, 0, 0, 0, 0, 0))
first <- tibble::tibble(gutenberg_id = 1:7, downloads = c(10, 400, 300, 9, 9, 9, 50))

test_that("the sets are English texts, with eligibility as far as it applies now", {
  s <- novels:::floorTestSets(catalogue, spgc, first, issued_by = "2026-10-08")
  # 4 is not a text, 5 and 6 are not exactly "en"
  expect_identical(s$calibration, c(1L, 3L, 7L))
  # 3 was issued too late for a full first window; 7 has no stratum
  expect_identical(s$eligible, c(1L, 2L))
  expect_identical(s$bottom_quintile, 1L)
})

test_that("a book missing from the first snapshot is in no set", {
  s <- novels:::floorTestSets(catalogue, spgc, first[first$gutenberg_id != 1, ],
                              issued_by = "2026-10-08")
  expect_false(1L %in% unlist(s))
})

test_that("floorTestSets names a missing column", {
  expect_error(novels:::floorTestSets(catalogue[, -2], spgc, first, "2026-10-08"),
               "Type")
  expect_error(novels:::floorTestSets(catalogue, spgc, first, NA), "single date")
})

ids <- 1:200
a <- tibble::tibble(gutenberg_id = ids, downloads = ids * 3L)

test_that("identical rankings give 1, reversed give -1, on the books in both", {
  b <- tibble::tibble(gutenberg_id = c(ids, 999L), downloads = c(ids, 0L))
  r <- novels:::floorPersistence(a, b, list(all = ids, extra = c(ids, 999L)), n_boot = 50)
  expect_equal(r$spearman, c(1, 1))
  expect_identical(r$n, c(200L, 200L))
  expect_identical(r$reading, c("persistent", "persistent"))
  rev_b <- tibble::tibble(gutenberg_id = ids, downloads = rev(ids))
  expect_equal(novels:::floorPersistence(a, rev_b, list(all = ids), n_boot = 50)$spearman, -1)
})

test_that("zero counts are kept, and too few books or no variation give NA", {
  z <- tibble::tibble(gutenberg_id = ids, downloads = c(rep(0L, 100), 101:200))
  r <- novels:::floorPersistence(a, z, list(all = ids, two = 1:2, flat = 1:100),
                                 n_boot = 50)
  expect_identical(r$n, c(200L, 2L, 100L))
  expect_true(r$spearman[1] > 0.8)
  expect_true(all(is.na(r$spearman[2:3])))
  expect_true(all(is.na(r$reading[2:3])))
})

test_that("the interval is deterministic and leaves the caller's random state alone", {
  set.seed(1)
  before <- .Random.seed
  noisy <- tibble::tibble(gutenberg_id = ids, downloads = sample(ids))
  state <- .Random.seed
  r1 <- novels:::floorPersistence(a, noisy, list(all = ids), n_boot = 200)
  expect_identical(.Random.seed, state)
  r2 <- novels:::floorPersistence(a, noisy, list(all = ids), n_boot = 200)
  expect_identical(r1, r2)
  expect_true(r1$ci_low <= r1$spearman && r1$spearman <= r1$ci_high)
  expect_false(identical(before, state))
})

test_that("malformed snapshots fail with an actionable message", {
  dup <- tibble::tibble(gutenberg_id = c(1L, 1L), downloads = c(1L, 2L))
  neg <- tibble::tibble(gutenberg_id = 1:2, downloads = c(1L, -2L))
  expect_error(novels:::floorPersistence(dup, a, list(all = 1L)), "one row per book")
  expect_error(novels:::floorPersistence(a, neg, list(all = 1L)), "negative")
  expect_error(novels:::floorPersistence(a, a, list(1:3)), "named list")
})
