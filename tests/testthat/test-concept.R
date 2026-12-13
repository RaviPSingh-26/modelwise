test_that("mw_concept lists topics and finds cards", {
  lst <- mw_concept()
  expect_s3_class(lst, "mw_concept_list")
  expect_gte(length(lst$topics), 10)
  expect_output(print(lst), "overdispersion")
  card <- mw_concept("overdispersion")
  expect_s3_class(card, "mw_concept")
  expect_output(print(card), "Rule of thumb")
})

test_that("partial and spaced names work, bad names fail", {
  expect_equal(mw_concept("odds")$id, "odds_ratio")
  expect_equal(mw_concept("Odds ratio")$id, "odds_ratio")
  expect_error(mw_concept("zzz"), "Available")
  expect_error(mw_concept(1), "single character")
})

test_that("every card has all required parts", {
  need <- c("title", "what", "why", "rule", "mistake", "takeaway", "code")
  for (nm in names(modelwise:::mw_cards)) {
    expect_true(all(need %in% names(modelwise:::mw_cards[[nm]])), info = nm)
  }
})
