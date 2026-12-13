test_that("equidispersed counts pass and overdispersed counts fail", {
  set.seed(11)
  x <- rnorm(600)
  ok <- rpois(600, exp(1 + 0.4 * x))
  bad <- rnbinom(600, mu = exp(1 + 0.4 * x), size = 0.8)
  r_ok <- mw_dispersion(glm(ok ~ x, family = poisson))
  r_bad <- mw_dispersion(glm(bad ~ x, family = poisson))
  expect_equal(r_ok$verdict[1], "pass")
  expect_equal(r_bad$verdict[1], "fail")
  expect_lt(r_ok$statistic[1], 1.3)
  expect_gt(r_bad$statistic[1], 2)
})

test_that("Pearson dispersion matches a manual calculation", {
  d <- mw_simulate(300)
  fit <- glm(y_count ~ x1, family = poisson, data = d)
  expect_equal(mw_dispersion(fit)$statistic[1], sum(residuals(fit, "pearson")^2) / df.residual(fit))
})

test_that("excess zeros are detected when zeros are inflated", {
  set.seed(12)
  x <- rnorm(800)
  y <- rpois(800, exp(1 + 0.3 * x)); y[sample(800, 300)] <- 0
  res <- mw_dispersion(glm(y ~ x, family = poisson))
  expect_equal(res$verdict[res$check == "excess zeros"], "fail")
})

test_that("negative binomial and quasi-Poisson models are accepted", {
  skip_if_not_installed("MASS")
  d <- mw_simulate(400)
  nb <- MASS::glm.nb(y_count ~ x1, data = d)
  expect_equal(mw_dispersion(nb)$verdict[1], "pass")
  q <- mw_dispersion(glm(y_count ~ x1, family = quasipoisson, data = d))
  expect_equal(q$verdict[q$check == "excess zeros"], "not checked")
})

test_that("wrong model types are rejected", {
  d <- mw_simulate(100)
  expect_error(mw_dispersion(lm(y_cont ~ x1, data = d)), "Poisson")
  expect_error(mw_dispersion(glm(y_bin ~ x1, family = binomial, data = d)), "Poisson")
  expect_output(print(mw_dispersion(glm(y_pois ~ x1, family = poisson, data = d))), "overdispersion")
})
