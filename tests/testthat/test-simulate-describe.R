test_that("mw_simulate returns the documented columns and is reproducible", {
  d <- mw_simulate(100, seed = 1)
  expect_equal(nrow(d), 100)
  expect_true(all(c("x1", "x2", "group", "y_cont", "y_pos", "y_bin", "y_count", "y_pois") %in% names(d)))
  expect_true(all(d$y_pos > 0))
  expect_true(all(d$y_bin %in% 0:1))
  expect_identical(d, mw_simulate(100, seed = 1))
})

test_that("mw_simulate does not disturb the user's random seed", {
  set.seed(42); a <- runif(1)
  set.seed(42); invisible(mw_simulate(50)); b <- runif(1)
  expect_equal(a, b)
})

test_that("mw_describe computes the summaries correctly", {
  x <- c(0, 0, 1, 2, 5)
  res <- mw_describe(x)
  expect_s3_class(res, "mw_describe")
  expect_equal(res$mean, mean(x))
  expect_equal(res$variance, var(x))
  expect_equal(res$prop_zero, 0.4)
  m <- mean(x)
  expect_equal(res$skewness, mean((x - m)^3) / mean((x - m)^2)^1.5)
})

test_that("mw_describe flags overdispersed counts, skewed positives and binary data", {
  d <- mw_simulate(400)
  expect_match(mw_describe(d$y_count)$note, "negative binomial")
  expect_match(mw_describe(d$y_pos)$note, "log scale")
  expect_match(mw_describe(d$y_bin)$note, "logistic")
  expect_no_match(mw_describe(d$y_bin)$note, "Many zeros")
})

test_that("mw_describe handles data frames and bad input", {
  d <- mw_simulate(100)
  res <- mw_describe(d[c("y_cont", "y_pos")])
  expect_equal(nrow(res), 2)
  expect_error(mw_describe("a"), "numeric")
  expect_error(mw_describe(data.frame(a = letters)), "numeric columns")
  expect_error(mw_describe(c(1, 2)), "at least 3")
})

test_that("print methods run", {
  d <- mw_simulate(100)
  expect_output(print(mw_describe(d$y_cont)), "What this suggests")
})
