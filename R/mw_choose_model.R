#' Recommend a model family for an outcome
#'
#' Gives a starting model family, the checks to run and the usual pitfalls.
#' You can name the outcome type, or pass the outcome itself and let the
#' function infer the type.
#'
#' @param y Either one of `"continuous"`, `"positive"`, `"binary"`, `"count"`,
#'   or a numeric vector to infer the type from.
#' @param clustered Logical. Are observations grouped (for example flights on
#'   the same day)?
#' @param exposure Logical. For counts: do the units differ in opportunity
#'   (for example different numbers of scheduled flights)?
#'
#' @return An object of class `mw_choice` (a list) with the outcome type,
#'   the suggested model, an R call to start from, the checks and the pitfalls.
#' @examples
#' d <- mw_simulate(300)
#' mw_choose_model(d$y_count)
#' mw_choose_model("positive", clustered = TRUE)
#' @export
mw_choose_model <- function(y, clustered = FALSE, exposure = FALSE) {
  type <- if (is.character(y) && length(y) == 1) {
    match.arg(y, c("continuous", "positive", "binary", "count"))
  } else if (is.numeric(y)) {
    mw_infer_type(y)
  } else {
    stop("`y` must be an outcome type or a numeric vector.", call. = FALSE)
  }
  info <- switch(type,
                 continuous = list(
                   model = "Linear regression (OLS)",
                   call = "lm(y ~ x1 + x2, data = d)",
                   checks = c("mw_check_lm(): linearity, constant variance, normality, collinearity, influence",
                              "mw_robust_se(): compare OLS, HC3 and cluster-robust standard errors"),
                   pitfalls = c("Normality is not needed for unbiased estimates, but it matters for exact t/F tests and prediction intervals.",
                                "Prediction intervals for one observation are much wider than confidence intervals for the mean.")),
                 positive = list(
                   model = "Gamma GLM with log link, or linear model on log(y)",
                   call = "glm(y ~ x1 + x2, family = Gamma(link = \"log\"), data = d)",
                   checks = c("Plot the standard deviation against the mean in bins: a slope near 1 on log-log axes means constant coefficient of variation.",
                              "If you transform y, compare models with the Jacobian-corrected AIC (see mw_concept(\"retransformation\")))."),
                   pitfalls = c("exp(fitted log-value) is a median-type prediction, not a mean. Use a smearing factor for means.",
                                "Do not compare AIC of a log-scale model with an original-scale model without correction.")),
                 binary = list(
                   model = "Logistic regression",
                   call = "glm(y ~ x1 + x2, family = binomial, data = d)",
                   checks = c("mw_odds_ratios(): odds ratios per meaningful increment",
                              "Check calibration (predicted vs observed in bins) as well as ranking (AUC)."),
                   pitfalls = c("An odds ratio of 1.2 is not a 20% increase in probability.",
                                "Accuracy at a 0.5 threshold is misleading when the outcome is rare; choose a threshold from costs.")),
                 count = list(
                   model = if (exposure) "Poisson or negative binomial regression with an offset" else "Poisson or negative binomial regression",
                   call = if (exposure) "glm(y ~ x1 + offset(log(exposure)), family = poisson, data = d)" else "glm(y ~ x1 + x2, family = poisson, data = d)",
                   checks = c("mw_dispersion(): Pearson dispersion and excess zeros",
                              "Compare Poisson, negative binomial (MASS::glm.nb) and, if zeros are structural, zero-inflated models with mw_ic_table()."),
                   pitfalls = c("Poisson assumes variance equals the mean; real counts usually have more spread.",
                                if (exposure) "Without the offset you model counts, not rates, and units with more opportunity look riskier." else "If units have different exposure, add an offset.",
                                "Do not compare Poisson and zero-inflated Poisson with a naive chi-square test; use AIC/BIC."))
  )
  if (clustered) info$pitfalls <- c(info$pitfalls,
                                    "Observations in the same group are dependent: use cluster-robust standard errors and resample whole groups when bootstrapping.")
  out <- c(list(type = type, clustered = clustered, exposure = exposure), info)
  class(out) <- "mw_choice"
  out
}

mw_infer_type <- function(y) {
  y <- y[!is.na(y)]
  if (length(y) < 5) stop("Need at least 5 non-missing values to infer the type.", call. = FALSE)
  if (all(y %in% c(0, 1))) return("binary")
  if (all(y >= 0) && all(abs(y - round(y)) < 1e-8) && length(unique(y)) <= max(30, length(y) / 3)) return("count")
  if (all(y > 0) && mw_skew(y) > 1) return("positive")
  "continuous"
}

#' @export
print.mw_choice <- function(x, ...) {
  cat("<mw_choice> outcome type:", x$type, "\n\n")
  cat("Suggested model:\n  ", x$model, "\n", sep = "")
  cat("Starting call:\n  ", x$call, "\n\n", sep = "")
  cat("Checks to run:\n"); for (s in x$checks) cat(" -", s, "\n")
  cat("\nCommon pitfalls:\n"); for (s in x$pitfalls) cat(" -", s, "\n")
  invisible(x)
}
