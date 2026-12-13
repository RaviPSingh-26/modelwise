#' Compare models with AIC, BIC and Akaike weights
#'
#' Builds a table of log-likelihood, number of parameters, AIC, BIC, the
#' difference from the best model, and Akaike weights.
#'
#' @details
#' Information criteria are only comparable when every model describes the
#' **same response on the same scale** and uses the **same rows**. If some
#' models are fitted to a transformed response (for example `log(y)`), add the
#' Jacobian term with `loglik_adjust`, using [mw_jacobian()].
#'
#' @param models A list of fitted models, ideally named. Each must support
#'   [stats::logLik()].
#' @param loglik_adjust Optional named numeric vector of amounts to add to
#'   the log-likelihood of particular models (names must match `models`).
#'
#' @return An object of class `mw_ic_table`: a data frame sorted by AIC with
#'   `model`, `k`, `n`, `loglik`, `AIC`, `BIC`, `dAIC`, `w_AIC`, `dBIC` and `w_BIC`.
#' @examples
#' d <- mw_simulate(400)
#' m1 <- lm(y_cont ~ x1, data = d)
#' m2 <- lm(y_cont ~ x1 + x2, data = d)
#' mw_ic_table(list(small = m1, larger = m2))
#' @export
mw_ic_table <- function(models, loglik_adjust = NULL) {
  if (!is.list(models) || !is.null(attr(models, "class")) || !length(models)) {
    stop("`models` must be a non-empty plain list of fitted models, e.g. list(a = m1, b = m2).", call. = FALSE)
  }
  if (is.null(names(models))) names(models) <- paste0("model", seq_along(models))
  names(models)[names(models) == ""] <- paste0("model", which(names(models) == ""))
  ll <- vapply(models, function(m) as.numeric(stats::logLik(m)), numeric(1))
  k <- vapply(models, function(m) attr(stats::logLik(m), "df"), numeric(1))
  n <- vapply(models, function(m) stats::nobs(m), numeric(1))
  if (!is.null(loglik_adjust)) {
    bad <- setdiff(names(loglik_adjust), names(models))
    if (length(bad)) stop("`loglik_adjust` names not in `models`: ", paste(bad, collapse = ", "), call. = FALSE)
    ll[names(loglik_adjust)] <- ll[names(loglik_adjust)] + loglik_adjust
  }
  aic <- -2 * ll + 2 * k; bic <- -2 * ll + k * log(n)
  w <- function(d) { e <- exp(-d / 2); e / sum(e) }
  out <- data.frame(model = names(models), k = k, n = n, loglik = ll, AIC = aic, BIC = bic,
                    dAIC = aic - min(aic), w_AIC = w(aic - min(aic)), dBIC = bic - min(bic), w_BIC = w(bic - min(bic)),
                    stringsAsFactors = FALSE, row.names = NULL)
  out <- out[order(out$AIC), ]; rownames(out) <- NULL
  attr(out, "same_n") <- length(unique(n)) == 1
  class(out) <- c("mw_ic_table", "data.frame")
  out
}

#' Jacobian term for comparing a transformed-response model
#'
#' If a model is fitted to `w = (y^lambda - 1) / lambda` (or `log(y)` when
#' `lambda = 0`), its log-likelihood is for `w`, not `y`. Adding
#' `(lambda - 1) * sum(log(y))` puts it on the scale of `y`, so it can be
#' compared with models fitted to `y` directly.
#'
#' @param y The original, strictly positive response.
#' @param lambda The Box-Cox parameter (use 0 for a log transform).
#' @return A single number to add to the log-likelihood.
#' @examples
#' d <- mw_simulate(300)
#' m_raw <- lm(y_pos ~ x1, data = d)
#' m_log <- lm(log(y_pos) ~ x1, data = d)
#' mw_ic_table(list(raw = m_raw, log = m_log),
#'             loglik_adjust = c(log = mw_jacobian(d$y_pos, 0)))
#' @export
mw_jacobian <- function(y, lambda) {
  if (any(y <= 0, na.rm = TRUE)) stop("`y` must be strictly positive.", call. = FALSE)
  (lambda - 1) * sum(log(y), na.rm = TRUE)
}

#' @export
print.mw_ic_table <- function(x, digits = 3, ...) {
  cat("<mw_ic_table> lower AIC/BIC is better; weights sum to 1\n\n")
  d <- as.data.frame(unclass(x)); d[-1] <- lapply(d[-1], function(v) round(v, digits))
  print(d, row.names = FALSE)
  if (!isTRUE(attr(x, "same_n"))) cat("\nWarning: the models use different numbers of rows, so the criteria are not comparable.\n")
  cat("\nBest by AIC: ", x$model[which.min(x$AIC)], ". Best by BIC: ", x$model[which.min(x$BIC)], ".\n", sep = "")
  if (x$model[which.min(x$AIC)] != x$model[which.min(x$BIC)]) cat("AIC and BIC disagree: BIC charges more per parameter (log n vs 2), so it prefers simpler models.\n")
  cat("Only compare models with the same response on the same scale (see mw_jacobian()).\n")
  invisible(x)
}
