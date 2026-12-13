test_that("HC3 and cluster SEs match the sandwich package", {
  skip_if_not_installed("sandwich")
  d <- mw_simulate(300)
  fit <- lm(y_cont ~ x1 + x2, data = d)
  res <- mw_robust_se(fit, cluster = d$group)
  vc <- attr(res, "vcov")
  expect_equal(vc$hc3, sandwich::vcovHC(fit, type = "HC3"), ignore_attr = TRUE)
  expect_equal(vc$cluster, sandwich::vcovCL(fit, cluster = d$group), ignore_attr = TRUE)
})

test_that("OLS SEs match summary()", {
  d <- mw_simulate(200)
  fit <- lm(y_cont ~ x1 + x2, data = d)
  res <- mw_robust_se(fit)
  expect_equal(res$se_ols, unname(summary(fit)$coefficients[, 2]))
  expect_false("se_cluster" %in% names(res))
})

test_that("cluster SEs are larger for a between-group predictor", {
  set.seed(9)
  g <- rep(1:30, each = 10); xg <- rnorm(30)[g]
  y <- xg + rnorm(30)[g] + rnorm(300)
  res <- mw_robust_se(lm(y ~ xg), cluster = g)
  expect_gt(res$ratio_cluster[2], 1.3)
})

test_that("input validation works", {
  d <- mw_simulate(100)
  fit <- lm(y_cont ~ x1, data = d)
  expect_error(mw_robust_se(glm(y_bin ~ x1, family = binomial, data = d)), "lm")
  expect_error(mw_robust_se(fit, cluster = 1:3), "one value per observation")
  expect_output(print(mw_robust_se(fit, cluster = d$group)), "cluster")
})
