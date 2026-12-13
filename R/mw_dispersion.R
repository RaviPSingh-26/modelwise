#' Check overdispersion and excess zeros in a count model
#'
#' For a Poisson (or quasi-Poisson / negative binomial) model, computes the
#' Pearson dispersion statistic and compares the observed share of zeros with
#' the share the model implies.
#'
#' @details
#' The Pearson dispersion is the sum of squared Pearson residuals divided by the
#' residual degrees of freedom. A value near 1 means the variance matches the
#' model; clearly above 1 means more spread than the model allows
#' (overdispersion). The p-value uses a chi-square approximation and is a
#' rough guide. Fix overdispersion first (for example with a negative
#' binomial model); only consider zero-inflation if zeros are still in excess.
#'
#' @param model A fitted [stats::glm()] with a Poisson or quasi-Poisson
#'   family, or a negative binomial model from `MASS::glm.nb()`.
#'
#' @return An object of class `mw_dispersion`: a data frame with `check`,
#'   `statistic`, `p_value`, `verdict` and `meaning`.
#' @examples
#' d <- mw_simulate(400)
#' fit <- glm(y_count ~ x1, family = poisson, data = d)
#' mw_dispersion(fit)
#' @export
mw_dispersion <- function(model) {
  fam <- if (inherits(model, "glm")) model$family$family else ""
  is_nb <- grepl("^Negative Binomial", fam)
  if (!(fam %in% c("poisson", "quasipoisson") || is_nb)) {
    stop("`model` must be a Poisson, quasi-Poisson or negative binomial model.", call. = FALSE)
  }
  X2 <- sum(stats::residuals(model, type = "pearson")^2)
  dfr <- stats::df.residual(model); phi <- X2 / dfr
  p <- stats::pchisq(X2, dfr, lower.tail = FALSE)
  v <- if (phi <= 1.2) "pass" else if (phi <= 2) "warning" else "fail"
  rows <- list(data.frame(check = "overdispersion (Pearson)", statistic = phi, p_value = p, verdict = v,
                          meaning = switch(v,
                                           pass = paste0("Dispersion is ", round(phi, 2), ", close to 1: the variance assumption looks reasonable."),
                                           warning = paste0("Dispersion is ", round(phi, 2), ": mild overdispersion. Standard errors are too small; use quasi-Poisson or negative binomial."),
                                           fail = paste0("Dispersion is ", round(phi, 2), ": strong overdispersion. Poisson standard errors are far too small; use negative binomial.")),
                          stringsAsFactors = FALSE))
  y <- model$y; mu <- stats::fitted(model)
  if (fam == "quasipoisson") {
    rows[[2]] <- data.frame(check = "excess zeros", statistic = NA_real_, p_value = NA_real_, verdict = "not checked",
                            meaning = "Quasi-Poisson has no full distribution, so zeros cannot be compared.", stringsAsFactors = FALSE)
  } else {
    p0_exp <- if (is_nb) mean(stats::dnbinom(0, size = model$theta, mu = mu)) else mean(stats::dpois(0, mu))
    p0_obs <- mean(y == 0); gap <- p0_obs - p0_exp
    v2 <- if (gap <= 0.03) "pass" else if (gap <= 0.08) "warning" else "fail"
    rows[[2]] <- data.frame(check = "excess zeros", statistic = gap, p_value = NA_real_, verdict = v2,
                            meaning = sprintf("Observed share of zeros %.3f, model-implied %.3f (gap %+.3f). %s", p0_obs, p0_exp, gap,
                                              switch(v2, pass = "No sign of excess zeros.",
                                                     warning = "A modest excess. Fix overdispersion first, then re-check.",
                                                     fail = "A large excess. After allowing for overdispersion, consider a zero-inflated model if zeros can be structural (for example no event is possible).")),
                            stringsAsFactors = FALSE)
  }
  out <- do.call(rbind, rows); rownames(out) <- NULL
  class(out) <- c("mw_dispersion", "data.frame")
  out
}

#' @export
print.mw_dispersion <- function(x, ...) {
  cat("<mw_dispersion> checks for a count model\n\n")
  for (i in seq_len(nrow(x))) {
    tag <- switch(x$verdict[i], pass = "[PASS]   ", warning = "[WARNING]", fail = "[FAIL]   ", "[ -- ]   ")
    cat(tag, " ", x$check[i], "\n           ", x$meaning[i], "\n", sep = "")
  }
  invisible(x)
}
