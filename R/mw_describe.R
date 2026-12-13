# internal: skewness by hand (third standardised moment)
mw_skew <- function(x) {
  x <- x[!is.na(x)]
  m <- mean(x)
  mean((x - m)^3) / mean((x - m)^2)^1.5
}

#' Describe an outcome in plain language
#'
#' Reports the mean, variance, variance-to-mean ratio, skewness and share of
#' zeros of a numeric variable (or of every numeric column in a data frame),
#' and adds a short note on what the pattern suggests for modelling.
#'
#' @param x A numeric vector or a data frame.
#' @param ... Not used.
#'
#' @return An object of class `mw_describe`: a data frame with one row per
#'   variable and a `note` column. Printing it shows the notes.
#' @examples
#' d <- mw_simulate(300)
#' mw_describe(d$y_count)
#' mw_describe(d[c("y_cont", "y_pos", "y_count")])
#' @export
mw_describe <- function(x, ...) {
  if (is.data.frame(x)) {
    cols <- x[vapply(x, is.numeric, logical(1))]
    if (ncol(cols) == 0) stop("`x` has no numeric columns.", call. = FALSE)
    rows <- Map(mw_describe_one, cols, names(cols))
  } else if (is.numeric(x)) {
    rows <- list(mw_describe_one(x, deparse(substitute(x))))
  } else {
    stop("`x` must be a numeric vector or a data frame.", call. = FALSE)
  }
  out <- do.call(rbind, rows)
  rownames(out) <- NULL
  class(out) <- c("mw_describe", "data.frame")
  out
}

mw_describe_one <- function(x, name) {
  n_all <- length(x)
  x <- x[!is.na(x)]
  if (length(x) < 3) stop("Need at least 3 non-missing values.", call. = FALSE)
  m <- mean(x); v <- stats::var(x)
  sk <- mw_skew(x)
  z <- mean(x == 0)
  is_count <- all(x >= 0) && all(abs(x - round(x)) < 1e-8)
  ratio <- if (m > 0) v / m else NA_real_
  notes <- character()
  if (is_count && !is.na(ratio) && length(unique(x)) > 2) {
    if (ratio > 1.5) notes <- c(notes, "Counts with variance well above the mean (marginal ratio; confirm after fitting with mw_dispersion()): Poisson may be too narrow, so consider negative binomial.")
    else notes <- c(notes, "Counts with variance close to the mean: Poisson is a reasonable start.")
  }
  if (z > 0.3 && !all(x %in% c(0, 1))) notes <- c(notes, "Many zeros: check whether some zeros are structural (zero-inflation).")
  if (!is_count && all(x > 0) && sk > 1) notes <- c(notes, "Positive and right-skewed: consider a log scale or a Gamma model.")
  if (!is_count && sk > 1 && any(x <= 0)) notes <- c(notes, "Right-skewed: the mean sits above the typical value; report the median too.")
  if (all(x %in% c(0, 1))) notes <- c(notes, "Binary outcome: use logistic regression and report probabilities, not only labels.")
  if (!length(notes)) notes <- "No strong warning from these summaries."
  data.frame(variable = name, n = length(x), n_missing = n_all - length(x),
             mean = m, variance = v, var_to_mean = ratio, skewness = sk, prop_zero = z,
             note = paste(notes, collapse = " "), stringsAsFactors = FALSE)
}

#' @export
print.mw_describe <- function(x, digits = 3, ...) {
  cat("<mw_describe> summary of outcome(s)\n\n")
  num <- as.data.frame(unclass(x))[c("variable", "n", "mean", "variance", "var_to_mean", "skewness", "prop_zero")]
  num[-1] <- lapply(num[-1], function(v) round(v, digits))
  print(num, row.names = FALSE)
  cat("\nWhat this suggests:\n")
  for (i in seq_len(nrow(x))) cat(" -", x$variable[i], ":", x$note[i], "\n")
  invisible(x)
}
