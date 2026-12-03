#' Detect outliers in a numeric vector
#'
#' Flags observations falling outside Tukey interquartile range (IQR) fences
#' or exceeding a specified absolute z-score threshold.
#'
#' @param x A numeric vector.
#' @param method Character string specifying the detection rule: `"iqr"`
#'   (default) or `"zscore"`.
#' @param threshold Numeric cutoff multiplier. Defaults to `1.5` for `"iqr"`
#'   and `3` for `"zscore"`.
#' @return A list containing `method`, `threshold`, `lower`, `upper`,
#'   `indices`, `values`, and `count`.
#' @examples
#' detect_outliers(mtcars$hp)
#' detect_outliers(mtcars$mpg, method = "zscore", threshold = 2.5)
#' @export
detect_outliers <- function(x, method = c("iqr", "zscore"), threshold = NULL) {
  if (!is.numeric(x)) {
    stop("`x` must be a numeric vector.", call. = FALSE)
  }
  method <- match.arg(method)
  if (is.null(threshold)) {
    threshold <- if (method == "iqr") 1.5 else 3
  }
  if (!is.numeric(threshold) || length(threshold) != 1L || threshold <= 0) {
    stop("`threshold` must be a single positive number.", call. = FALSE)
  }

  valid_idx <- which(!is.na(x))
  x_clean <- x[valid_idx]

  if (length(x_clean) == 0L) {
    return(list(
      method = method,
      threshold = threshold,
      lower = NA_real_,
      upper = NA_real_,
      indices = integer(0),
      values = numeric(0),
      count = 0L
    ))
  }

  if (method == "iqr") {
    q1 <- unname(stats::quantile(x_clean, 0.25))
    q3 <- unname(stats::quantile(x_clean, 0.75))
    spread <- q3 - q1
    lower <- q1 - threshold * spread
    upper <- q3 + threshold * spread
  } else {
    mu <- mean(x_clean)
    sigma <- stats::sd(x_clean)
    if (is.na(sigma) || sigma == 0) {
      lower <- mu
      upper <- mu
    } else {
      lower <- mu - threshold * sigma
      upper <- mu + threshold * sigma
    }
  }

  flagged <- which(x_clean < lower | x_clean > upper)
  list(
    method = method,
    threshold = threshold,
    lower = lower,
    upper = upper,
    indices = valid_idx[flagged],
    values = x_clean[flagged],
    count = length(flagged)
  )
}

#' Summarize distribution skewness and excess kurtosis
#'
#' Computes sample skewness and excess kurtosis for a numeric vector and
#' classifies the overall symmetry of the distribution.
#'
#' @param x A numeric vector.
#' @param na.rm Logical; should missing values be removed before calculation?
#'   Defaults to `TRUE`.
#' @return A list with components `skewness`, `excess_kurtosis`, and `shape`.
#' @examples
#' dist_shape(mtcars$mpg)
#' dist_shape(mtcars$wt)
#' @export
dist_shape <- function(x, na.rm = TRUE) {
  if (!is.numeric(x)) {
    stop("`x` must be a numeric vector.", call. = FALSE)
  }
  if (na.rm) {
    x <- x[!is.na(x)]
  }
  n <- length(x)
  if (n < 4L || anyNA(x)) {
    return(list(
      skewness = NA_real_,
      excess_kurtosis = NA_real_,
      shape = "undetermined"
    ))
  }

  mu <- mean(x)
  s <- stats::sd(x)
  if (s == 0) {
    return(list(
      skewness = NA_real_,
      excess_kurtosis = NA_real_,
      shape = "constant"
    ))
  }

  z <- (x - mu) / s
  skew <- mean(z^3)
  kurt <- mean(z^4) - 3

  shape <- if (skew > 0.5) {
    "right-skewed"
  } else if (skew < -0.5) {
    "left-skewed"
  } else {
    "approximately symmetric"
  }

  list(
    skewness = skew,
    excess_kurtosis = kurt,
    shape = shape
  )
}

#' Screen a numeric variable and construct a var_screen S3 object
#'
#' Combines sample size, missingness, central tendency, spread, distribution
#' shape, and outlier diagnostics into a structured `"var_screen"` object.
#'
#' @param x A numeric vector.
#' @param name Optional character label for the variable. Defaults to the
#'   deparsed expression passed to `x`.
#' @param method Outlier detection method passed to [detect_outliers()]:
#'   `"iqr"` (default) or `"zscore"`.
#' @param threshold Optional outlier cutoff multiplier passed to
#'   [detect_outliers()].
#' @return An object of class `"var_screen"`.
#' @examples
#' s <- screen_var(mtcars$hp, name = "Horsepower")
#' print(s)
#' summary(s)
#' @export
screen_var <- function(x, name = NULL, method = c("iqr", "zscore"), threshold = NULL) {
  if (!is.numeric(x)) {
    stop("`x` must be a numeric vector.", call. = FALSE)
  }
  if (is.null(name)) {
    name <- deparse(substitute(x))
  }

  n_missing <- sum(is.na(x))
  x_clean <- x[!is.na(x)]
  n_valid <- length(x_clean)

  out <- list(
    name = as.character(name)[1L],
    n = n_valid,
    missing = n_missing,
    mean = if (n_valid > 0L) mean(x_clean) else NA_real_,
    sd = if (n_valid > 1L) stats::sd(x_clean) else NA_real_,
    median = if (n_valid > 0L) stats::median(x_clean) else NA_real_,
    iqr = if (n_valid > 0L) stats::IQR(x_clean) else NA_real_,
    shape = dist_shape(x_clean, na.rm = FALSE),
    outliers = detect_outliers(x, method = method, threshold = threshold)
  )
  class(out) <- "var_screen"
  out
}

#' Print method for var_screen objects
#'
#' @param x An object of class `"var_screen"`.
#' @param digits Integer number of decimal places for rounding numeric output.
#'   Defaults to `3`.
#' @param ... Additional arguments passed to or from other methods.
#' @return Invisibly returns `x`.
#' @export
print.var_screen <- function(x, digits = 3, ...) {
  cat("Variable Screen:", x$name, "\n")
  cat("  Valid n:", x$n, "| Missing:", x$missing, "\n")
  cat(
    "  Mean (SD):", round(x$mean, digits),
    paste0("(", round(x$sd, digits), ")"), "\n"
  )
  cat(
    "  Median (IQR):", round(x$median, digits),
    paste0("(", round(x$iqr, digits), ")"), "\n"
  )
  cat(
    "  Shape:", x$shape$shape,
    paste0("(skew = ", round(x$shape$skewness, digits),
           ", excess kurt = ", round(x$shape$excess_kurtosis, digits), ")"),
    "\n"
  )
  cat(
    "  Outliers [", x$outliers$method, ", cutoff = ", x$outliers$threshold, "]: ",
    x$outliers$count, " flagged\n",
    sep = ""
  )
  invisible(x)
}

#' Summary method for var_screen objects
#'
#' Converts a `"var_screen"` diagnostic object into a single-row data frame
#' suitable for combining across multiple screened variables.
#'
#' @param object An object of class `"var_screen"`.
#' @param ... Additional arguments passed to or from other methods.
#' @return A one-row `data.frame` summarizing key screening metrics.
#' @export
summary.var_screen <- function(object, ...) {
  data.frame(
    variable = object$name,
    n = object$n,
    missing = object$missing,
    mean = object$mean,
    sd = object$sd,
    median = object$median,
    iqr = object$iqr,
    skewness = object$shape$skewness,
    excess_kurtosis = object$shape$excess_kurtosis,
    outliers = object$outliers$count,
    stringsAsFactors = FALSE
  )
}

