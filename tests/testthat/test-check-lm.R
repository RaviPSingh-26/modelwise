test_that("a well-behaved model mostly passes", {
  set.seed(1)
  d <- data.frame(x1 = rnorm(400), x2 = rnorm(400))
  d$y <- 1 + d$x1 - d$x2 + rnorm(400)
  res <- mw_check_lm(lm(y ~ x1 + x2, data = d))
  expect_s3_class(res, "mw_check_lm")
  expect_equal(res$verdict[res$check == "constant variance"], "pass")
  expect_equal(res$verdict[res$check == "normality of residuals"], "pass")
  expect_equal(res$verdict[res$check == "independence within groups"], "not checked")
})

test_that("non-constant variance is detected", {
  set.seed(2)
  x <- runif(500, 1, 10)
  y <- 2 + x + rnorm(500, sd = x)
  res <- mw_check_lm(lm(y ~ x))
  expect_equal(res$verdict[res$check == "constant variance"], "fail")
})

test_that("curvature is detected", {
  set.seed(3)
  x <- runif(400, -3, 3)
  y <- x^2 + rnorm(400, sd = 0.5)
  res <- mw_check_lm(lm(y ~ x))
  expect_true(res$verdict[res$check == "linearity"] %in% c("warning", "fail"))
})

test_that("skewed residuals are flagged", {
  set.seed(4)
  x <- rnorm(500)
  y <- 1 + x + rexp(500)^2
  res <- mw_check_lm(lm(y ~ x))
  expect_true(res$verdict[res$check == "normality of residuals"] %in% c("warning", "fail"))
})

test_that("collinearity is detected", {
  set.seed(5)
  x1 <- rnorm(300); x2 <- x1 + rnorm(300, sd = 0.05)
  y <- x1 + rnorm(300)
  res <- mw_check_lm(lm(y ~ x1 + x2))
  expect_equal(res$verdict[res$check == "multicollinearity"], "fail")
})

test_that("within-group dependence is detected with cluster", {
  d <- mw_simulate(500)
  res <- mw_check_lm(lm(y_cont ~ x1 + x2, data = d), cluster = d$group)
  expect_true(res$verdict[res$check == "independence within groups"] %in% c("warning", "fail"))
})

test_that("input validation works", {
  d <- mw_simulate(100)
  expect_error(mw_check_lm(glm(y_bin ~ x1, family = binomial, data = d)), "lm")
  expect_error(mw_check_lm("a"), "lm")
  expect_error(mw_check_lm(lm(y_cont ~ x1, data = d), cluster = 1:5), "one value per observation")
})

test_that("print and plot run", {
  d <- mw_simulate(100)
  res <- mw_check_lm(lm(y_cont ~ x1 + x2, data = d))
  expect_output(print(res), "Summary")
  pdf(NULL); on.exit(dev.off())
  expect_silent(plot(res))
})
