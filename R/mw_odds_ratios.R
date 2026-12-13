#' Odds ratios for chosen increments
#'
#' Reports odds ratios from a logistic regression for a meaningful change in
#' each predictor (for example 5 mph of wind instead of 1 mph), with
#' profile-likelihood confidence intervals where possible.
#'
#' @param model A fitted [stats::glm()] object with a binomial family.
#' @param increments Optional named numeric vector, for example
#'   `c(x1 = 0.5)`. Terms not listed use an increment of 1.
#' @param level Confidence level (default 0.95).
#' @param profile Logical. Use profile-likelihood intervals (default `TRUE`);
#'   falls back to Wald intervals if profiling fails.
#'
#' @return An object of class `mw_odds_ratios`: a data frame with `term`,
#'   `increment`, `odds_ratio`, `lo`, `hi`, `p_value` and `meaning`.
#' @examples
#' d <- mw_simulate(400)
#' fit <- glm(y_bin ~ x1 + x2, family = binomial, data = d)
#' mw_odds_ratios(fit, increments = c(x1 = 0.5))
#' @export
mw_odds_ratios <- function(model, increments = NULL, level = 0.95, profile = TRUE) {
  if (!inherits(model, "glm") || !identical(model$family$family, "binomial")) {
    stop("`model` must be a glm() fitted with family = binomial.", call. = FALSE)
  }
  cf <- stats::coef(model); terms <- setdiff(names(cf), "(Intercept)")
  if (!length(terms)) stop("The model has no predictors.", call. = FALSE)
  inc <- stats::setNames(rep(1, length(terms)), terms)
  if (!is.null(increments)) {
    if (is.null(names(increments)) || !is.numeric(increments)) stop("`increments` must be a named numeric vector.", call. = FALSE)
    bad <- setdiff(names(increments), terms)
    if (length(bad)) stop("Unknown term(s) in `increments`: ", paste(bad, collapse = ", "),
                          ". Available: ", paste(terms, collapse = ", "), call. = FALSE)
    inc[names(increments)] <- increments
  }
  ci <- NULL; method <- "profile likelihood"
  if (profile) {
    if (getRversion() < "4.4.0") try(loadNamespace("MASS"), silent = TRUE)
    ci <- tryCatch(suppressMessages(stats::confint(model, level = level)), error = function(e) NULL)
  }
  if (is.null(ci)) { ci <- stats::confint.default(model, level = level); method <- "Wald" }
  ci <- ci[terms, , drop = FALSE]
  b <- cf[terms]
  lo_b <- pmin(ci[, 1] * inc, ci[, 2] * inc); hi_b <- pmax(ci[, 1] * inc, ci[, 2] * inc)
  orr <- exp(b * inc)
  pv <- summary(model)$coefficients[terms, 4]
  pct <- 100 * (orr - 1)
  out <- data.frame(term = terms, increment = unname(inc), odds_ratio = unname(orr),
                    lo = unname(exp(lo_b)), hi = unname(exp(hi_b)), p_value = unname(pv),
                    meaning = sprintf("Each +%g in %s multiplies the odds by %.3f (%+.1f%% in odds).", inc, terms, orr, pct),
                    stringsAsFactors = FALSE)
  rownames(out) <- NULL
  attr(out, "method") <- method; attr(out, "level") <- level
  attr(out, "baseline") <- mean(model$y)
  class(out) <- c("mw_odds_ratios", "data.frame")
  out
}

#' Convert an odds ratio into a probability
#'
#' Shows what an odds ratio does to a probability at a given baseline
#' probability. It makes clear that an odds ratio of 1.2 is not a 20% rise in
#' probability.
#'
#' @param odds_ratio Odds ratio(s).
#' @param baseline Baseline probability, strictly between 0 and 1.
#' @return The new probability.
#' @examples
#' mw_or_to_prob(1.2, baseline = 0.3)
#' @export
mw_or_to_prob <- function(odds_ratio, baseline) {
  if (any(baseline <= 0 | baseline >= 1)) stop("`baseline` must be strictly between 0 and 1.", call. = FALSE)
  odds_ratio * baseline / (1 - baseline + odds_ratio * baseline)
}

#' @export
print.mw_odds_ratios <- function(x, digits = 3, ...) {
  cat("<mw_odds_ratios> ", attr(x, "level") * 100, "% intervals (", attr(x, "method"), ")\n\n", sep = "")
  d <- as.data.frame(unclass(x))[c("term", "increment", "odds_ratio", "lo", "hi", "p_value")]
  d[-1] <- lapply(d[-1], function(v) signif(v, digits))
  print(d, row.names = FALSE)
  cat("\nIn words:\n"); for (m in x$meaning) cat(" -", m, "\n")
  p0 <- attr(x, "baseline")
  if (!is.na(p0) && p0 > 0 && p0 < 1) {
    cat("\nRemember: an odds ratio changes the odds, not the probability. With a baseline probability of ",
        round(p0, 3), ", an odds ratio of 1.2 moves it to ", round(mw_or_to_prob(1.2, p0), 3), ".\n", sep = "")
  }
  invisible(x)
}
