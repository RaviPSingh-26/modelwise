#' Simulate a small example dataset
#'
#' Creates data with one outcome of each type (continuous, positive-skewed,
#' binary, overdispersed count and equidispersed count), two predictors and a
#' grouping variable whose groups share a random effect. It is meant for
#' examples, tests and teaching.
#'
#' @param n Number of rows (default 500).
#' @param n_groups Number of groups (for example days) (default 25).
#' @param seed Random seed (default 2026).
#'
#' @return A data frame with columns `x1`, `x2`, `group`, `y_cont`, `y_pos`,
#'   `y_bin`, `y_count` (overdispersed) and `y_pois` (equidispersed).
#' @examples
#' d <- mw_simulate(200)
#' head(d)
#' @export
mw_simulate <- function(n = 500, n_groups = 25, seed = 2026) {
  stopifnot(is.numeric(n), n >= 10, is.numeric(n_groups), n_groups >= 2)
  old <- if (exists(".Random.seed", envir = globalenv())) get(".Random.seed", envir = globalenv()) else NULL
  on.exit(if (!is.null(old)) assign(".Random.seed", old, envir = globalenv()), add = TRUE)
  set.seed(seed)
  group <- factor(sample(seq_len(n_groups), n, replace = TRUE))
  g_eff <- stats::rnorm(n_groups, 0, 0.8)[as.integer(group)]
  x1 <- stats::rnorm(n)
  x2 <- stats::rnorm(n)
  data.frame(
    x1 = x1, x2 = x2, group = group,
    y_cont = 2 + 1.5 * x1 - 0.8 * x2 + g_eff + stats::rnorm(n),
    y_pos = exp(0.5 + 0.4 * x1 + stats::rnorm(n, 0, 0.6)),
    y_bin = stats::rbinom(n, 1, stats::plogis(-0.5 + 0.8 * x1 - 0.5 * x2)),
    y_count = stats::rnbinom(n, mu = exp(0.8 + 0.5 * x1), size = 1.2),
    y_pois = stats::rpois(n, exp(0.8 + 0.5 * x1))
  )
}
