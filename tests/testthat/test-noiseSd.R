# Synthetic books: a level per book, then independent windows around it.
books <- function(n, k, seed, draw) {
  set.seed(seed)
  level <- exp(stats::rnorm(n, log(20), 1.2))
  matrix(draw(n * k, rep(level, k)), nrow = n)
}
poissonCounts <- function(n = 4000, k = 4, seed = 1) {
  books(n, k, seed, function(size, mu) stats::rpois(size, mu))
}

test_that("Poisson counts give s close to sqrt of the level, as point 4(c) says", {
  got <- noiseSdTable(poissonCounts())
  expect_equal(nrow(got), 10)
  expect_equal(sum(got$books), 4000)
  ratio <- got$s / got$poisson
  expect_true(all(abs(ratio - 1) < 0.15))
})

test_that("overdispersed counts give s above the Poisson value", {
  over <- books(4000, 4, 2, function(size, mu) stats::rnbinom(size, mu = mu, size = 2))
  got <- noiseSdTable(over)
  expect_true(all(got$s[got$mean_earlier > 5] > 1.5 * got$poisson[got$mean_earlier > 5]))
})

test_that("W's windows split as point 4(c) names, and five split two and three", {
  expect_equal(noiseSplit(4), list(earlier = 1:2, later = 3:4))
  expect_equal(noiseSplit(3), list(earlier = 1L, later = 2:3))
  expect_equal(noiseSplit(2), list(earlier = 1:2, later = 1:2))
  expect_equal(noiseSplit(5), list(earlier = 1:2, later = 3:5))
  got <- noiseSdTable(poissonCounts(k = 3))
  expect_equal(attr(got, "earlier"), 1L)
  expect_equal(attr(got, "later"), 2:3)
})

test_that("s is the root of the decile's mean sample variance over the later part", {
  # Ten books per decile: earlier windows set the decile, later ones vary.
  earlier <- rep(1:10, each = 10) * 10
  x3 <- earlier + rep(c(-2, 2), 50)
  x4 <- earlier - rep(c(-2, 2), 50)
  got <- noiseSdTable(cbind(earlier, earlier, x3, x4))
  expect_equal(got$books, rep(10, 10))
  expect_equal(got$s, rep(sqrt(mean((x3 - x4)[1:10]^2 / 2)), 10))
  expect_equal(got$s, rep(sqrt(8), 10))
})

test_that("tied means merge deciles and leave none empty", {
  # Half the books never downloaded: the first five cuts are all 0.
  counts <- poissonCounts(n = 1000)
  counts[1:500, ] <- 0
  got <- noiseSdTable(counts)
  expect_lt(nrow(got), 10)
  expect_true(all(got$books >= 1))
  expect_equal(sum(got$books), 1000)
  expect_equal(got$upper[1], 0)
  expect_lt(got$s[1], 0.1) # the zeros, with a few low Poisson books
  # A cut between two values leaves a decile empty until merged.
  gap <- cbind(c(rep(0, 15), rep(10, 85)), 0, 1, 1)
  merged <- noiseSdTable(gap)
  expect_true(all(merged$books >= 1))
  expect_equal(sum(merged$books), 100)
})

test_that("noiseFunction reads the decile containing m, and the end deciles beyond", {
  table <- tibble::tibble(upper = c(1, 5, Inf), s = c(0.5, 2, 7))
  s <- noiseFunction(table)
  expect_equal(c(s(0), s(1), s(1.01), s(5), s(6), s(1e9), s(-1)),
               c(0.5, 0.5, 2, 2, 7, 7, 0.5))
  finite <- noiseFunction(tibble::tibble(upper = c(1, 5), s = c(0.5, 2)))
  expect_equal(finite(100), 2)
})

test_that("the filed CSV reads back to the same s(m)", {
  got <- noiseSdTable(poissonCounts())
  path <- tempfile(fileext = ".csv")
  readr::write_csv(got, path)
  back <- readr::read_csv(path, show_col_types = FALSE)
  levels <- c(0, got$upper[2:9], 1e6)
  expect_equal(vapply(levels, noiseFunction(back), numeric(1)),
               vapply(levels, noiseFunction(got), numeric(1)))
})

test_that("the estimate drives waveLabelRule's step 4", {
  rule <- waveLabelRule(noiseFunction(noiseSdTable(poissonCounts())))
  expect_equal(attr(rule(as.numeric(1:500) * 25), "band"), "20/80")
})

test_that("noiseSdTable and noiseFunction reject what they cannot use", {
  expect_error(noiseSdTable(matrix(1:20, ncol = 1)), "Poisson rule")
  expect_error(noiseSdTable(matrix(c(1, NA), nrow = 10, ncol = 2)), "finite counts")
  expect_error(noiseSdTable(matrix(-1, nrow = 10, ncol = 2)), "finite counts")
  expect_error(noiseSdTable(data.frame(a = 1:10, b = 1:10)), "numeric matrix")
  expect_error(noiseSdTable(matrix(1, nrow = 5, ncol = 2)), "at least 10")
  expect_error(noiseSplit(1), "at least 2")
  expect_error(noiseFunction(tibble::tibble(upper = c(5, 1), s = 1:2)), "increasing")
  expect_error(noiseFunction(tibble::tibble(upper = 1, s = -1)), "increasing")
  expect_error(noiseFunction(tibble::tibble(upper = 1, s = 1))(1:2), "one level")
})
