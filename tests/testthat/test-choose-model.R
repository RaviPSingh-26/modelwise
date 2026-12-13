test_that("mw_choose_model works from a named type", {
  expect_equal(mw_choose_model("continuous")$type, "continuous")
  expect_match(mw_choose_model("positive")$model, "Gamma")
  expect_match(mw_choose_model("binary")$model, "Logistic")
  expect_match(mw_choose_model("count")$model, "Poisson")
  expect_error(mw_choose_model("nonsense"))
})

test_that("mw_choose_model infers the type from data", {
  d <- mw_simulate(400)
  expect_equal(mw_choose_model(d$y_bin)$type, "binary")
  expect_equal(mw_choose_model(d$y_count)$type, "count")
  expect_equal(mw_choose_model(d$y_pos)$type, "positive")
  expect_equal(mw_choose_model(d$y_cont)$type, "continuous")
})

test_that("clustered and exposure options change the advice", {
  expect_true(any(grepl("Cluster|cluster", mw_choose_model("continuous", clustered = TRUE)$pitfalls)))
  expect_match(mw_choose_model("count", exposure = TRUE)$call, "offset")
  expect_false(grepl("offset", mw_choose_model("count")$call))
})

test_that("bad input is rejected and printing works", {
  expect_error(mw_choose_model(list(1)), "outcome type")
  expect_error(mw_choose_model(c(1, 2)), "at least 5")
  expect_output(print(mw_choose_model("count")), "Suggested model")
})
