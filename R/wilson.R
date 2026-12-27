#' Validate scalar confidence level
#' @keywords internal
#' @noRd
.check_conf_level <- function(conf.level) {
  if (!is.numeric(conf.level) || length(conf.level) != 1L ||
      is.na(conf.level) || !is.finite(conf.level) ||
      conf.level <= 0 || conf.level >= 1) {
    stop("'conf.level' must be a single finite number strictly between 0 and 1.",
         call. = FALSE)
  }
  as.numeric(conf.level)
}

#' Compute Wilson score confidence intervals from proportion and sample size
#' @keywords internal
#' @noRd
.wilson_core <- function(p, n, conf.level) {
  z <- stats::qnorm((1 + conf.level) / 2)
  z2 <- z * z
  denom <- 1 + z2 / n
  center <- (p + z2 / (2 * n)) / denom
  half <- (z * sqrt((p * (1 - p)) / n + z2 / (4 * n * n))) / denom
  lower <- pmax(0, center - half)
  upper <- pmin(1, center + half)
  list(
    center = center,
    half = half,
    lower = lower,
    upper = upper,
    width = upper - lower
  )
}

#' Wilson Score Confidence Interval for Binomial Proportions
#'
#' Computes Wilson (1927) score confidence intervals for one or more binomial
#' proportions without continuity correction. Unlike the Wald interval, the
#' Wilson interval remains strictly inside \code{[0, 1]} and retains good
#' coverage near boundaries (\code{x = 0} or \code{x = n}) and at small \code{n}.
#'
#' @param x Non-negative integer vector of success counts.
#' @param n Positive integer vector of trial counts. Recycled against \code{x}
#'   if one vector has length 1.
#' @param conf.level Confidence level for the two-sided interval; must lie
#'   strictly in \code{(0, 1)}. Defaults to \code{0.95}.
#'
#' @return A data frame of class \code{c("statlint_wilson", "data.frame")} with
#'   columns \code{x}, \code{n}, \code{estimate}, \code{center}, \code{lower},
#'   \code{upper}, \code{width}, and \code{conf.level}.
#'
#' @references
#' Wilson, E. B. (1927). Probable inference, the law of succession, and
#' statistical inference. \emph{Journal of the American Statistical Association},
#' 22(158), 209--212.
#'
#' @examples
#' wilson_ci(x = c(0, 15, 50, 10), n = c(10, 20, 100, 10))
#'
#' @export
wilson_ci <- function(x, n, conf.level = 0.95) {
  conf.level <- .check_conf_level(conf.level)

  if (!is.numeric(x) || !is.numeric(n)) {
    stop("'x' and 'n' must be numeric vectors.", call. = FALSE)
  }
  lx <- length(x)
  ln <- length(n)
  if (lx == 0L || ln == 0L) {
    stop("'x' and 'n' must be non-empty.", call. = FALSE)
  }
  if (lx != ln) {
    if (lx == 1L) {
      x <- rep(x, ln)
    } else if (ln == 1L) {
      n <- rep(n, lx)
    } else {
      stop("'x' and 'n' must have the same length (or length 1).", call. = FALSE)
    }
  }
  if (anyNA(x) || anyNA(n) || any(!is.finite(x)) || any(!is.finite(n))) {
    stop("'x' and 'n' must contain finite non-missing values.", call. = FALSE)
  }
  if (any(x != floor(x)) || any(n != floor(n))) {
    stop("'x' and 'n' must be integer-valued counts.", call. = FALSE)
  }
  if (any(n <= 0)) {
    stop("All elements of 'n' must be strictly positive.", call. = FALSE)
  }
  if (any(x < 0) || any(x > n)) {
    stop("All elements of 'x' must satisfy 0 <= x <= n.", call. = FALSE)
  }

  p_hat <- as.numeric(x) / as.numeric(n)
  core <- .wilson_core(p_hat, as.numeric(n), conf.level)

  out <- data.frame(
    x = as.numeric(x),
    n = as.numeric(n),
    estimate = p_hat,
    center = core$center,
    lower = core$lower,
    upper = core$upper,
    width = core$width,
    conf.level = rep(conf.level, length(p_hat)),
    stringsAsFactors = FALSE
  )
  class(out) <- c("statlint_wilson", "data.frame")
  out
}

#' @export
print.statlint_wilson <- function(x, digits = 4L, ...) {
  fmt <- data.frame(
    x = x$x,
    n = x$n,
    estimate = round(x$estimate, digits),
    lower = round(x$lower, digits),
    upper = round(x$upper, digits),
    width = round(x$width, digits),
    conf.level = x$conf.level,
    stringsAsFactors = FALSE
  )
  print.data.frame(fmt, row.names = FALSE, ...)
  invisible(x)
}
