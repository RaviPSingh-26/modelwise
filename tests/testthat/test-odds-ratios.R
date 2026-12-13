test_that("odds ratios equal exp(coef) for increment 1", {
  d <- mw_simulate(400)
  fit <- glm(y_bin ~ x1 + x2, family = binomial, data = d)
  res <- mw_odds_ratios(fit)
  expect_equal(res$odds_ratio, unname(exp(coef(fit)[-1])))
  expect_true(all(res$lo < res$odds_ratio & res$odds_ratio < res$hi))
})

test_that("increments rescale the odds ratio and interval", {
  d <- mw_simulate(400)
  fit <- glm(y_bin ~ x1 + x2, family = binomial, data = d)
  res <- mw_odds_ratios(fit, increments = c(x1 = 0.5), profile = FALSE)
  expect_equal(res$odds_ratio[res$term == "x1"], unname(exp(0.5 * coef(fit)["x1"])))
  ci <- confint.default(fit)["x1", ]
  expect_equal(res$lo[res$term == "x1"], unname(exp(0.5 * ci[1])))
})

test_that("negative increments swap the interval ends correctly", {
  d <- mw_simulate(400)
  fit <- glm(y_bin ~ x1, family = binomial, data = d)
  res <- mw_odds_ratios(fit, increments = c(x1 = -1), profile = FALSE)
  expect_lt(res$lo, res$hi)
  expect_equal(res$odds_ratio, unname(exp(-coef(fit)["x1"])))
})

test_that("input validation works", {
  d <- mw_simulate(100)
  expect_error(mw_odds_ratios(lm(y_cont ~ x1, data = d)), "binomial")
  fit <- glm(y_bin ~ x1, family = binomial, data = d)
  expect_error(mw_odds_ratios(fit, increments = c(zzz = 1)), "Unknown term")
  expect_error(mw_odds_ratios(fit, increments = 1), "named")
  expect_output(print(mw_odds_ratios(fit)), "odds, not the probability")
})

test_that("mw_or_to_prob gives the right probability", {
  expect_equal(mw_or_to_prob(1, 0.3), 0.3)
  expect_equal(mw_or_to_prob(2, 0.5), 2 / 3)
  expect_lt(mw_or_to_prob(1.2, 0.3) / 0.3, 1.2)
  expect_error(mw_or_to_prob(1.2, 1.5), "between 0 and 1")
})
