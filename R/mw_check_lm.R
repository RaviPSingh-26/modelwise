#' Check the assumptions of a linear model
#'
#' Runs a set of checks on a model fitted with [stats::lm()] and returns a
#' verdict (pass, warning or fail) for each, with a plain-language meaning.
#' Checks: linearity, constant variance, normality of residuals,
#' multicollinearity, influential points and (if `cluster` is given)
#' independence within groups.
#'
#' @details
#' * **Linearity**: tests whether the squared fitted values add explanatory
#'   power (a simple RESET-type test).
#' * **Constant variance**: Breusch-Pagan test (Koenker form), computed by hand.
#' * **Normality**: skewness and excess kurtosis of the standardised
#'   residuals. A Shapiro-Wilk test is deliberately not used because with large
#'   samples it rejects trivial departures.
#' * **Multicollinearity**: variance inflation factor for each model-matrix
#'   column. Polynomial and interaction terms are expected to inflate it; for
#'   factors use generalised VIF (`car::vif()`).
#' * **Influence**: Cook's distance.
#' * **Independence**: intra-group correlation of residuals (ANOVA estimator)
#'   and the design effect.
#'
#' @param model A fitted [stats::lm()] object.
#' @param cluster Optional vector (same length as the data used) identifying
#'   groups whose observations may be dependent, such as the day.
#'
#' @return An object of class `mw_check_lm`: a data frame with columns `check`,
#'   `statistic`, `p_value`, `verdict` and `meaning`. Use `plot()` for
#'   diagnostic plots.
#' @examples
#' d <- mw_simulate(300)
#' fit <- lm(y_cont ~ x1 + x2, data = d)
#' res <- mw_check_lm(fit, cluster = d$group)
#' res
#' plot(res)
#' @export
mw_check_lm <- function(model, cluster = NULL) {
  if (!inherits(model, "lm") || inherits(model, "glm")) {
    stop("`model` must be a model fitted with lm().", call. = FALSE)
  }
  r <- stats::resid(model); f <- stats::fitted(model)
  X <- stats::model.matrix(model); n <- length(r); k <- ncol(X)
  if (anyNA(stats::coef(model))) stop("The model has aliased (NA) coefficients; remove redundant terms first.", call. = FALSE)
  if (!is.null(cluster) && length(cluster) != n) {
    stop("`cluster` must have one value per observation used in the model (", n, ").", call. = FALSE)
  }
  rows <- list()
  add <- function(check, statistic, p, verdict, meaning) {
    rows[[length(rows) + 1]] <<- data.frame(check = check, statistic = statistic, p_value = p,
                                            verdict = verdict, meaning = meaning, stringsAsFactors = FALSE)
  }
  vd <- function(p) if (is.na(p)) "not checked" else if (p >= 0.05) "pass" else if (p >= 0.001) "warning" else "fail"

  # linearity (RESET-type)
  lin <- tryCatch({
    y <- f + r
    fit2 <- stats::lm(y ~ X - 1 + I(f^2))
    cf <- summary(fit2)$coefficients
    c(stat = unname(cf[nrow(cf), "t value"]), p = unname(cf[nrow(cf), "Pr(>|t|)"]))
  }, error = function(e) c(stat = NA_real_, p = NA_real_))
  v <- vd(lin["p"])
  add("linearity", lin["stat"], lin["p"], v,
      switch(v, pass = "No sign that squared fitted values explain more: a straight-line form looks adequate.",
             warning = "Some sign of curvature: look at residuals vs fitted and consider a polynomial or spline term.",
             fail = "Clear curvature: the mean is not linear in the predictors. Add a nonlinear term or transform.",
             "Could not be computed."))

  # constant variance (Breusch-Pagan, Koenker)
  if (k > 1) {
    aux <- stats::lm(r^2 ~ X[, -1, drop = FALSE])
    stat <- n * summary(aux)$r.squared
    p <- stats::pchisq(stat, k - 1, lower.tail = FALSE)
  } else { stat <- NA_real_; p <- NA_real_ }
  v <- vd(p)
  add("constant variance", stat, p, v,
      switch(v, pass = "Residual spread does not clearly change with the predictors.",
             warning = "Spread changes somewhat: report robust (HC3) standard errors.",
             fail = "Spread clearly changes: use robust standard errors (mw_robust_se()) or model the variance.",
             "Not applicable (no predictors)."))

  # normality of residuals
  sr <- stats::rstandard(model)
  sk <- mw_skew(sr); ek <- mean((sr - mean(sr))^4) / mean((sr - mean(sr))^2)^2 - 3
  v <- if (abs(sk) > 2 || abs(ek) > 7) "fail" else if (abs(sk) > 1 || abs(ek) > 3) "warning" else "pass"
  add("normality of residuals", sk, NA_real_, v,
      switch(v, pass = paste0("Residuals look roughly symmetric (skewness ", round(sk, 2), ", excess kurtosis ", round(ek, 2), ")."),
             warning = paste0("Residuals are skewed or heavy-tailed (skewness ", round(sk, 2), ", excess kurtosis ", round(ek, 2), "). Estimates stay unbiased, but normal-theory prediction intervals may be off."),
             fail = paste0("Strongly non-normal residuals (skewness ", round(sk, 2), ", excess kurtosis ", round(ek, 2), "). Consider a transformation, a Gamma model or empirical prediction intervals.")))

  # multicollinearity
  if (k > 2) {
    vif <- vapply(2:k, function(j) {
      fit <- stats::lm.fit(X[, -j, drop = FALSE], X[, j])
      rss <- sum(fit$residuals^2); tss <- sum((X[, j] - mean(X[, j]))^2)
      if (tss == 0) NA_real_ else 1 / max(rss / tss, 1e-12)
    }, numeric(1))
    mv <- max(vif, na.rm = TRUE); worst <- colnames(X)[1 + which.max(vif)]
    v <- if (mv >= 10) "fail" else if (mv >= 5) "warning" else "pass"
    add("multicollinearity", mv, NA_real_, v,
        switch(v, pass = paste0("Largest VIF is ", round(mv, 1), ": predictors are not strongly overlapping."),
               warning = paste0("Largest VIF is ", round(mv, 1), " (", worst, "). Coefficients may be unstable."),
               fail = paste0("Largest VIF is ", round(mv, 1), " (", worst, "). Remove, combine or centre predictors. Polynomial and interaction terms inflate VIF unless centred.")))
  } else add("multicollinearity", NA_real_, NA_real_, "not checked", "Needs at least two predictors.")

  # influence
  cd <- stats::cooks.distance(model); mx <- max(cd, na.rm = TRUE)
  n_flag <- sum(cd > 4 / n, na.rm = TRUE)
  v <- if (mx >= 1) "fail" else if (mx >= 0.5) "warning" else "pass"
  add("influential points", mx, NA_real_, v,
      switch(v, pass = paste0("Largest Cook's distance is ", signif(mx, 2), "; ", n_flag, " points exceed the 4/n guide but none is dominant."),
             warning = paste0("Largest Cook's distance is ", signif(mx, 2), ". Refit without the top points and see whether conclusions change."),
             fail = paste0("Largest Cook's distance is ", signif(mx, 2), ". A single point is driving the fit; investigate it.")))

  # independence within clusters
  if (!is.null(cluster)) {
    g <- factor(cluster); G <- nlevels(g)
    if (G < 2) stop("`cluster` needs at least two groups.", call. = FALSE)
    a <- stats::anova(stats::lm(r ~ g)); msb <- a[["Mean Sq"]][1]; msw <- a[["Mean Sq"]][2]
    sz <- as.numeric(table(g)); n0 <- (n - sum(sz^2) / n) / (G - 1)
    icc <- (msb - msw) / (msb + (n0 - 1) * msw)
    deff <- max(1, 1 + (mean(sz) - 1) * icc)
    v <- if (deff >= 3) "fail" else if (deff >= 1.5) "warning" else "pass"
    add("independence within groups", deff, NA_real_, v,
        switch(v, pass = paste0("Design effect ", round(deff, 2), " (ICC ", round(icc, 3), "): little within-group dependence."),
               warning = paste0("Design effect ", round(deff, 2), " (ICC ", round(icc, 3), "): standard errors are somewhat too small. Use cluster-robust errors."),
               fail = paste0("Design effect ", round(deff, 2), " (ICC ", round(icc, 3), "): the effective sample size is about ", round(n / deff), " not ", n, ". Use cluster-robust errors and resample whole groups.")))
  } else add("independence within groups", NA_real_, NA_real_, "not checked", "Supply `cluster` (for example the day) to check dependence between observations.")

  out <- do.call(rbind, rows); rownames(out) <- NULL
  out$statistic <- unname(out$statistic); out$p_value <- unname(out$p_value)
  attr(out, "model") <- model; attr(out, "cooks") <- cd
  class(out) <- c("mw_check_lm", "data.frame")
  out
}

#' @export
print.mw_check_lm <- function(x, ...) {
  cat("<mw_check_lm> assumption checks for a linear model\n\n")
  for (i in seq_len(nrow(x))) {
    tag <- switch(x$verdict[i], pass = "[PASS]   ", warning = "[WARNING]", fail = "[FAIL]   ", "[ -- ]   ")
    cat(tag, " ", x$check[i], "\n", sep = "")
    cat("           ", x$meaning[i], "\n", sep = "")
  }
  tab <- table(factor(x$verdict, c("pass", "warning", "fail", "not checked")))
  cat("\nSummary: ", tab[["pass"]], " pass, ", tab[["warning"]], " warning, ", tab[["fail"]], " fail, ",
      tab[["not checked"]], " not checked.\n", sep = "")
  invisible(x)
}

#' @param x A `mw_check_lm` object.
#' @param ... Not used.
#' @rdname mw_check_lm
#' @export
plot.mw_check_lm <- function(x, ...) {
  model <- attr(x, "model"); cd <- attr(x, "cooks")
  f <- stats::fitted(model); r <- stats::resid(model); sr <- stats::rstandard(model)
  op <- graphics::par(mfrow = c(2, 2), mar = c(4, 4, 3, 1)); on.exit(graphics::par(op))
  graphics::plot(f, r, xlab = "Fitted values", ylab = "Residuals", main = "Residuals vs fitted (linearity)", pch = 16, col = "#0072B280")
  graphics::abline(h = 0, lty = 2); graphics::lines(stats::lowess(f, r), col = "#D55E00", lwd = 2)
  stats::qqnorm(sr, main = "Normal Q-Q (normality)", pch = 16, col = "#0072B280"); stats::qqline(sr, lty = 2)
  graphics::plot(f, sqrt(abs(sr)), xlab = "Fitted values", ylab = "sqrt(|standardised residual|)", main = "Scale-location (constant variance)", pch = 16, col = "#0072B280")
  graphics::lines(stats::lowess(f, sqrt(abs(sr))), col = "#D55E00", lwd = 2)
  graphics::plot(cd, type = "h", xlab = "Observation", ylab = "Cook's distance", main = "Influence", col = "#0072B2")
  graphics::abline(h = 4 / length(cd), lty = 2)
  invisible(x)
}
