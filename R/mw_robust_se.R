#' Compare OLS, HC3 and cluster-robust standard errors
#'
#' Computes three standard errors for each coefficient of a linear model:
#' the usual OLS ones, heteroscedasticity-robust HC3 ones, and (if `cluster`
#' is supplied) cluster-robust ones. A ratio far from 1 shows how much the
#' usual standard errors mislead.
#'
#' The calculations are done directly with matrix algebra, so no extra
#' package is required. They match `sandwich::vcovHC(type = "HC3")` and
#' `sandwich::vcovCL()` with default settings.
#'
#' @param model A fitted [stats::lm()] object.
#' @param cluster Optional vector identifying groups of dependent
#'   observations (one value per observation used in the model).
#'
#' @return An object of class `mw_robust_se`: a data frame with columns `term`,
#'   `estimate`, `se_ols`, `se_hc3`, and, if `cluster` is given, `se_cluster` and
#'   `ratio_cluster` (cluster SE divided by OLS SE). The covariance matrices
#'   are stored in the attribute `vcov`.
#' @examples
#' d <- mw_simulate(300)
#' fit <- lm(y_cont ~ x1 + x2, data = d)
#' mw_robust_se(fit, cluster = d$group)
#' @export
mw_robust_se <- function(model, cluster = NULL) {
  if (!inherits(model, "lm") || inherits(model, "glm")) {
    stop("`model` must be a model fitted with lm().", call. = FALSE)
  }
  if (anyNA(stats::coef(model))) stop("The model has aliased (NA) coefficients.", call. = FALSE)
  X <- stats::model.matrix(model); e <- stats::resid(model)
  n <- nrow(X); k <- ncol(X)
  if (!is.null(cluster) && length(cluster) != n) {
    stop("`cluster` must have one value per observation used in the model (", n, ").", call. = FALSE)
  }
  bread <- chol2inv(qr.R(qr(X)))
  h <- stats::hatvalues(model)
  w3 <- e / (1 - h)
  V_hc3 <- bread %*% crossprod(X * w3) %*% bread
  V_ols <- stats::vcov(model)
  out <- data.frame(term = colnames(X), estimate = unname(stats::coef(model)),
                    se_ols = sqrt(diag(V_ols)), se_hc3 = sqrt(diag(V_hc3)), stringsAsFactors = FALSE)
  vc <- list(ols = V_ols, hc3 = V_hc3)
  if (!is.null(cluster)) {
    g <- factor(cluster); G <- nlevels(g)
    if (G < 2) stop("`cluster` needs at least two groups.", call. = FALSE)
    S <- rowsum(X * e, g)
    adj <- G / (G - 1) * (n - 1) / (n - k)
    V_cl <- adj * bread %*% crossprod(S) %*% bread
    out$se_cluster <- sqrt(diag(V_cl)); out$ratio_cluster <- out$se_cluster / out$se_ols
    vc$cluster <- V_cl; attr(out, "n_clusters") <- G
  }
  rownames(out) <- NULL
  attr(out, "vcov") <- vc
  class(out) <- c("mw_robust_se", "data.frame")
  out
}

#' @export
print.mw_robust_se <- function(x, digits = 4, ...) {
  cat("<mw_robust_se> standard errors for a linear model\n\n")
  d <- as.data.frame(unclass(x)); keep <- setdiff(names(d), character())
  d[-1] <- lapply(d[-1], function(v) round(v, digits))
  print(d, row.names = FALSE)
  if ("ratio_cluster" %in% names(x)) {
    j <- which.max(x$ratio_cluster)
    cat("\nLargest cluster/OLS ratio: ", round(x$ratio_cluster[j], 2), " for ", x$term[j], " (", attr(x, "n_clusters"), " clusters).\n", sep = "")
    if (x$ratio_cluster[j] > 1.3) cat("OLS standard errors look too small for at least one term: use the cluster-robust ones.\n",
                                      "(Predictors that vary mostly between groups are hit hardest; those varying within groups are hit least.)\n", sep = "")
    else cat("Cluster-robust and OLS standard errors are similar.\n")
  } else cat("\nNo `cluster` given: only OLS and HC3 compared. A large gap between them signals non-constant variance.\n")
  invisible(x)
}
