mw_cards <- list(
  overdispersion = list(
    title = "Overdispersion",
    what = "Count data whose variance is larger than the model allows. Poisson assumes variance equals the mean.",
    why = "Standard errors from a Poisson model are too small, so effects look more certain than they are. Example: delayed flights per airport-day vary more than a Poisson model expects.",
    rule = "Compute the Pearson dispersion (mw_dispersion()). Near 1 is fine; clearly above 1 means use a negative binomial or quasi-Poisson model.",
    mistake = "Judging dispersion from the raw variance-to-mean ratio of the outcome. Check it after fitting the covariates.",
    takeaway = "If the spread is bigger than the mean, Poisson is overconfident.",
    code = "fit <- glm(y ~ x, family = poisson, data = d)\nmw_dispersion(fit)"),
  odds_ratio = list(
    title = "Odds ratio",
    what = "How much the odds of an event are multiplied when a predictor increases by a chosen amount.",
    why = "Logistic regression coefficients are on the log-odds scale. Odds ratios are easier to read but are often mistaken for changes in probability.",
    rule = "Choose a meaningful increment (for example 5 mph, not 1 mph). To talk about probability, convert at a baseline with mw_or_to_prob().",
    mistake = "Saying an odds ratio of 1.2 means a 20% higher probability. It means 20% higher odds.",
    takeaway = "Odds ratios multiply odds, not probabilities.",
    code = "fit <- glm(y ~ x, family = binomial, data = d)\nmw_odds_ratios(fit, increments = c(x = 5))"),
  design_effect = list(
    title = "Design effect (clustered data)",
    what = "How much the variance of an estimate is inflated because observations in the same group are alike.",
    why = "Flights on the same day share weather and congestion, so 1000 flights may carry the information of far fewer independent ones.",
    rule = "Estimate the intra-group correlation (ICC); design effect = 1 + (average group size - 1) x ICC. Use cluster-robust standard errors and resample whole groups.",
    mistake = "Treating every row as independent, and splitting train/test by row instead of by group.",
    takeaway = "Effective sample size = n / design effect.",
    code = "fit <- lm(y ~ x, data = d)\nmw_check_lm(fit, cluster = d$group)\nmw_robust_se(fit, cluster = d$group)"),
  heteroscedasticity = list(
    title = "Non-constant variance (heteroscedasticity)",
    what = "The spread of the errors changes with the predictors or with the fitted value.",
    why = "Ordinary standard errors become wrong, so tests and intervals mislead. Typical for positive, skewed outcomes where spread grows with the mean.",
    rule = "Look at the scale-location plot and the Breusch-Pagan check. Use robust (HC3) standard errors, or model on a log scale or with a Gamma model.",
    mistake = "Relying on the R-squared or the coefficients alone and ignoring how the residual spread behaves.",
    takeaway = "Unequal spread does not bias the slope; it breaks the standard errors.",
    code = "fit <- lm(y ~ x, data = d)\nmw_check_lm(fit)\nmw_robust_se(fit)"),
  aic_bic = list(
    title = "AIC and BIC",
    what = "Scores that reward fit and penalise complexity. AIC adds 2 per parameter; BIC adds log(n) per parameter.",
    why = "Adding variables always improves fit on the data used. These scores guard against overfitting.",
    rule = "Use AIC when predicting; BIC when you want a leaner explanation. A variable enters under AIC if it lowers -2 log-likelihood by more than 2, under BIC by more than log(n).",
    mistake = "Comparing models with different rows or different response scales without correcting for it.",
    takeaway = "BIC is stricter than AIC once n is above about 7.",
    code = "mw_ic_table(list(small = m1, large = m2))"),
  retransformation = list(
    title = "Retransformation after a log model",
    what = "Predictions from a model for log(y) give a median-type value when exponentiated, not the mean.",
    why = "The mean of a skewed variable is larger than its median, so exp(prediction) understates the average outcome.",
    rule = "Multiply by a smearing factor, mean(exp(residuals)), for a mean prediction. When comparing information criteria with a model for y, add the Jacobian term with mw_jacobian().",
    mistake = "Calling exp(fitted) the expected value. Or comparing AIC of log(y) and y models directly.",
    takeaway = "exp(mean of log y) is not the mean of y.",
    code = "mw_ic_table(list(raw = m_raw, log = m_log),\n            loglik_adjust = c(log = mw_jacobian(d$y, 0)))"),
  calibration = list(
    title = "Calibration vs discrimination",
    what = "Discrimination (for example AUC) is how well a model ranks cases. Calibration is whether predicted probabilities match observed frequencies.",
    why = "A model can rank well and still say 40% when the truth is 20%. Decisions that use probabilities need calibration.",
    rule = "Bin predictions into groups with equal counts and compare the average predicted probability with the observed share in each bin.",
    mistake = "Reporting only AUC, or only accuracy at a 0.5 threshold when the event is rare.",
    takeaway = "AUC says nothing about whether the probabilities are right.",
    code = "# predicted probabilities: predict(fit, newdata, type = \"response\")"),
  offset = list(
    title = "Offset (exposure) in count models",
    what = "A term with a fixed coefficient of 1 that lets a count model describe rates when units have different opportunity.",
    why = "An airport with more scheduled flights will have more delays even at the same delay rate.",
    rule = "Use offset(log(exposure)) in the model formula. Coefficients then become rate ratios.",
    mistake = "Modelling raw counts when exposure varies, so bigger units look riskier.",
    takeaway = "Counts need an offset when exposure varies; coefficients are then rate ratios.",
    code = "glm(delayed ~ wind + offset(log(scheduled)), family = poisson, data = d)"),
  zero_inflation = list(
    title = "Zero-inflation",
    what = "More zeros than a count distribution predicts, because some units can never have the event.",
    why = "On a calm, clear day an airport may have no cancellations at all because no weather event could cause one: a structural zero.",
    rule = "First allow for overdispersion (negative binomial). If zeros are still in excess and structural zeros make operational sense, try a zero-inflated model and compare with AIC/BIC.",
    mistake = "Using a zero-inflated model just because there are many zeros. Overdispersion alone can produce them.",
    takeaway = "Many zeros do not automatically mean zero-inflation.",
    code = "mw_dispersion(fit)   # check the excess-zeros line"),
  extrapolation = list(
    title = "Extrapolation",
    what = "Predicting for combinations of predictors that are rare or absent in the data used to fit the model.",
    why = "The model does not know what happens outside its data. Predictions there rest on assumptions, not evidence.",
    rule = "Compare each prediction profile with the observed range of every predictor, and count similar cases in the data.",
    mistake = "Checking each variable alone. A combination such as long-haul, evening and bad weather can be rare even if each part is common.",
    takeaway = "A prediction is only as good as the data near it.",
    code = "range(d$x); sum(abs(d$x - x_new) < tolerance)"),
  prediction_interval = list(
    title = "Confidence interval vs prediction interval",
    what = "A confidence interval is for the average outcome at given predictor values. A prediction interval is for one new observation.",
    why = "Individual outcomes scatter around the average, so a single flight is far less predictable than the typical flight.",
    rule = "Use a confidence interval to describe the mean, and a prediction interval to describe a single case. With skewed residuals, an empirical interval from residual quantiles is more honest than a symmetric one.",
    mistake = "Presenting the narrow confidence interval as if it applied to individual cases.",
    takeaway = "The mean can be well known while any single outcome is not.",
    code = "predict(fit, newdata, interval = \"prediction\")")
)

#' Short concept cards
#'
#' Prints a short card explaining a statistical idea: what it is, why it
#' matters, a rule of thumb, a common mistake and a one-line takeaway. Call it
#' without arguments to see the available topics.
#'
#' @param topic The topic name (partial matches work), or `NULL` to list topics.
#'
#' @return An object of class `mw_concept` (invisibly printed).
#' @examples
#' mw_concept()
#' mw_concept("overdispersion")
#' @export
mw_concept <- function(topic = NULL) {
  if (is.null(topic)) {
    out <- list(topics = vapply(mw_cards, function(z) z$title, character(1)))
    class(out) <- "mw_concept_list"
    return(out)
  }
  if (!is.character(topic) || length(topic) != 1) stop("`topic` must be a single character string.", call. = FALSE)
  key <- tolower(gsub("[ -]+", "_", topic))
  hit <- names(mw_cards)[names(mw_cards) == key]
  if (!length(hit)) hit <- names(mw_cards)[startsWith(names(mw_cards), key)]
  if (!length(hit)) hit <- names(mw_cards)[grepl(key, names(mw_cards), fixed = TRUE)]
  if (length(hit) != 1) {
    stop("No unique concept called '", topic, "'. Available: ", paste(names(mw_cards), collapse = ", "), call. = FALSE)
  }
  out <- c(list(id = hit), mw_cards[[hit]])
  class(out) <- "mw_concept"
  out
}

#' @export
print.mw_concept_list <- function(x, ...) {
  cat("<mw_concept> available topics (use mw_concept(\"name\")):\n\n")
  for (i in seq_along(x$topics)) cat(sprintf(" %-22s %s\n", names(x$topics)[i], x$topics[i]))
  invisible(x)
}

#' @export
print.mw_concept <- function(x, ...) {
  w <- function(label, text) cat(label, "\n", paste(strwrap(text, width = 78, indent = 2, exdent = 2), collapse = "\n"), "\n\n", sep = "")
  cat("== ", x$title, " ==\n\n", sep = "")
  w("What it is:", x$what); w("Why it matters:", x$why); w("Rule of thumb:", x$rule)
  w("Common mistake:", x$mistake); w("Takeaway:", x$takeaway)
  cat("In R:\n", paste0("  ", strsplit(x$code, "\n")[[1]], collapse = "\n"), "\n", sep = "")
  invisible(x)
}
