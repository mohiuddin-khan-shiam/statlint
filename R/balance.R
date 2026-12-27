#' Exact Hedges' J small-sample bias correction factor
#' @keywords internal
#' @noRd
.hedges_j <- function(df) {
  if (df <= 1) {
    stop("Degrees of freedom must exceed 1 for Hedges' g correction.",
         call. = FALSE)
  }
  if (df > 10000) {
    1 - 3 / (4 * df - 1)
  } else {
    exp(lgamma(df / 2) - 0.5 * log(df / 2) - lgamma((df - 1) / 2))
  }
}

#' Standardized Mean Difference: Cohen's d and Hedges' g
#'
#' Computes standardized mean difference for two independent samples or paired
#' observations, with optional exact Hedges (1981) small-sample bias correction
#' \code{J(df)} and approximate Hedges & Olkin (1985) asymptotic confidence
#' intervals.
#'
#' @param x Numeric vector for group 1 (or first condition if \code{paired = TRUE}).
#' @param y Numeric vector for group 2 (or second condition if \code{paired = TRUE}).
#' @param paired Logical; compute paired \code{d_z} / \code{g_z} on complete
#'   differences \code{x - y}. Defaults to \code{FALSE}.
#' @param hedges Logical; apply exact Hedges' correction factor \code{J(df)}.
#'   Defaults to \code{TRUE}.
#' @param conf.level Confidence level strictly in \code{(0, 1)}.
#' @param na.rm Logical; drop missing values before computation.
#'
#' @return A named list of class \code{"statlint_effect_size"} with fields
#'   \code{measure}, \code{estimate}, \code{cohens_d}, \code{hedges_g},
#'   \code{correction_j}, \code{se}, \code{ci_lower}, \code{ci_upper},
#'   \code{df}, \code{n1}, \code{n2}, \code{paired}, and \code{conf.level}.
#'
#' @references
#' Hedges, L. V. (1981). Distribution theory for Glass's estimator of effect
#' size and related estimators. \emph{Journal of Educational Statistics},
#' 6(2), 107--128.
#'
#' @examples
#' cohens_d(c(1.2, 2.3, 1.9, 2.5, 2.1), c(0.8, 1.1, 1.0, 1.3, 0.9))
#'
#' @export
cohens_d <- function(x, y, paired = FALSE, hedges = TRUE,
                     conf.level = 0.95, na.rm = TRUE) {
  conf.level <- .check_conf_level(conf.level)
  if (!is.numeric(x) || !is.numeric(y)) {
    stop("'x' and 'y' must be numeric vectors.", call. = FALSE)
  }

  if (paired) {
    if (length(x) != length(y)) {
      stop("For paired = TRUE, 'x' and 'y' must have equal length.",
           call. = FALSE)
    }
    keep <- if (na.rm) stats::complete.cases(x, y) else rep(TRUE, length(x))
    x <- x[keep]
    y <- y[keep]
    if (anyNA(x) || anyNA(y)) {
      stop("Missing values encountered with na.rm = FALSE.", call. = FALSE)
    }
    n <- length(x)
    if (n < 3L) {
      stop("Paired Hedges' g requires at least 3 complete pairs (df >= 2).",
           call. = FALSE)
    }
    diff_xy <- x - y
    s_d <- stats::sd(diff_xy)
    mean_d <- mean(diff_xy)
    df <- n - 1
    j_factor <- .hedges_j(df)

    if (s_d == 0) {
      d_val <- if (mean_d == 0) 0 else sign(mean_d) * Inf
      g_val <- d_val
      se_val <- NA_real_
      ci_lo <- NA_real_
      ci_hi <- NA_real_
    } else {
      d_val <- mean_d / s_d
      g_val <- j_factor * d_val
      se_d <- sqrt(1 / n + (d_val * d_val) / (2 * n))
      se_val <- if (hedges) j_factor * se_d else se_d
      est <- if (hedges) g_val else d_val
      z <- stats::qnorm((1 + conf.level) / 2)
      ci_lo <- est - z * se_val
      ci_hi <- est + z * se_val
    }
    n1 <- n
    n2 <- n
    measure <- if (hedges) "Hedges' g_z" else "Cohen's d_z"
  } else {
    if (na.rm) {
      x <- x[!is.na(x)]
      y <- y[!is.na(y)]
    } else if (anyNA(x) || anyNA(y)) {
      stop("Missing values encountered with na.rm = FALSE.", call. = FALSE)
    }
    n1 <- length(x)
    n2 <- length(y)
    if (n1 < 2L || n2 < 2L) {
      stop("Each group must have at least 2 non-missing observations.",
           call. = FALSE)
    }
    v1 <- stats::var(x)
    v2 <- stats::var(y)
    df <- n1 + n2 - 2
    s_pooled <- sqrt(((n1 - 1) * v1 + (n2 - 1) * v2) / df)
    mean_diff <- mean(x) - mean(y)
    j_factor <- .hedges_j(df)

    if (s_pooled == 0) {
      d_val <- if (mean_diff == 0) 0 else sign(mean_diff) * Inf
      g_val <- d_val
      se_val <- NA_real_
      ci_lo <- NA_real_
      ci_hi <- NA_real_
    } else {
      d_val <- mean_diff / s_pooled
      g_val <- j_factor * d_val
      se_d <- sqrt((n1 + n2) / (n1 * n2) + (d_val * d_val) / (2 * (n1 + n2)))
      se_val <- if (hedges) j_factor * se_d else se_d
      est <- if (hedges) g_val else d_val
      z <- stats::qnorm((1 + conf.level) / 2)
      ci_lo <- est - z * se_val
      ci_hi <- est + z * se_val
    }
    measure <- if (hedges) "Hedges' g" else "Cohen's d"
  }

  out <- list(
    measure = measure,
    estimate = if (hedges) g_val else d_val,
    cohens_d = d_val,
    hedges_g = g_val,
    correction_j = j_factor,
    se = se_val,
    ci_lower = ci_lo,
    ci_upper = ci_hi,
    df = df,
    n1 = n1,
    n2 = n2,
    paired = paired,
    conf.level = conf.level
  )
  class(out) <- "statlint_effect_size"
  out
}

#' @export
print.statlint_effect_size <- function(x, digits = 4L, ...) {
  design <- if (x$paired) "paired" else "independent"
  cat(sprintf("%s (%s, df = %g)\n", x$measure, design, x$df))
  cat(sprintf("  Estimate: %.*f (%g%% approx. CI [%.*f, %.*f])\n",
              digits, x$estimate, x$conf.level * 100,
              digits, x$ci_lower, digits, x$ci_upper))
  cat(sprintf("  Cohen's d = %.*f | Hedges' g = %.*f | J(df) = %.*f\n",
              digits, x$cohens_d, digits, x$hedges_g, digits, x$correction_j))
  invisible(x)
}

#' Weighted mean and reliability-weighted unbiased sample variance
#' @keywords internal
#' @noRd
.wtd_mean_var <- function(x, w = NULL) {
  if (is.null(w)) {
    return(list(mean = mean(x), var = stats::var(x)))
  }
  w_sum <- sum(w)
  if (w_sum <= 0) {
    return(list(mean = NA_real_, var = NA_real_))
  }
  m <- sum(w * x) / w_sum
  denom <- w_sum * w_sum - sum(w * w)
  v <- if (denom <= 0) {
    0
  } else {
    (w_sum * sum(w * (x - m)^2)) / denom
  }
  list(mean = m, var = v)
}

#' Covariate Standardized Mean Difference (SMD) Balance Table
#'
#' Builds a two-group covariate balance table using Austin (2009) standardized
#' mean differences: \code{(mean_cmp - mean_ref) / sqrt((var_ref + var_cmp) / 2)}
#' for continuous covariates and \code{(p_cmp - p_ref) / sqrt((p_ref * (1 - p_ref) + p_cmp * (1 - p_cmp)) / 2)}
#' for binary (logical or 0/1) covariates.
#'
#' @param data A data frame containing the treatment indicator and covariates.
#' @param treat Character scalar naming the two-level grouping column in
#'   \code{data}.
#' @param covariates Character vector of covariate column names in \code{data}.
#' @param threshold Balance threshold applied to \code{abs(smd)}. Defaults to
#'   \code{0.1}.
#' @param weights Optional numeric vector of non-negative observation weights
#'   (same length as \code{nrow(data)}).
#' @param reference Optional value in \code{data[[treat]]} to use as the
#'   reference group. Defaults to the first sorted unique level.
#'
#' @return A data frame of class \code{c("statlint_balance", "data.frame")} with
#'   columns \code{variable}, \code{type}, \code{mean_ref}, \code{sd_ref},
#'   \code{mean_cmp}, \code{sd_cmp}, \code{smd}, \code{abs_smd},
#'   \code{balanced}, \code{n_ref}, \code{n_cmp}, and \code{threshold}.
#'
#' @references
#' Austin, P. C. (2009). Balance diagnostics for comparing the distribution of
#' baseline covariates between treatment groups in propensity-score matched
#' samples. \emph{Statistics in Medicine}, 28(25), 3083--3107.
#'
#' @examples
#' df <- data.frame(
#'   treat = c(0, 0, 0, 0, 1, 1, 1, 1),
#'   age = c(40, 42, 39, 41, 41, 43, 40, 42),
#'   smoker = c(0, 1, 0, 0, 0, 1, 1, 0)
#' )
#' smd_balance(df, treat = "treat", covariates = c("age", "smoker"))
#'
#' @export
smd_balance <- function(data, treat, covariates, threshold = 0.1,
                        weights = NULL, reference = NULL) {
  if (!is.data.frame(data)) {
    stop("'data' must be a data frame.", call. = FALSE)
  }
  if (!is.character(treat) || length(treat) != 1L || !(treat %in% names(data))) {
    stop("'treat' must name an existing column in 'data'.", call. = FALSE)
  }
  if (!is.character(covariates) || length(covariates) == 0L ||
      !all(covariates %in% names(data))) {
    stop("'covariates' must be a non-empty vector of column names in 'data'.",
         call. = FALSE)
  }
  if (!is.numeric(threshold) || length(threshold) != 1L ||
      is.na(threshold) || !is.finite(threshold) || threshold <= 0) {
    stop("'threshold' must be a single positive finite number.", call. = FALSE)
  }
  if (!is.null(weights)) {
    if (!is.numeric(weights) || length(weights) != nrow(data) ||
        anyNA(weights) || any(!is.finite(weights)) || any(weights < 0)) {
      stop("'weights' must be a finite non-negative numeric vector of length nrow(data).",
           call. = FALSE)
    }
  }

  tr <- data[[treat]]
  levels_tr <- sort(unique(tr[!is.na(tr)]))
  if (length(levels_tr) != 2L) {
    stop("Column '", treat, "' must have exactly 2 unique non-missing levels.",
         call. = FALSE)
  }
  if (is.null(reference)) {
    ref_val <- levels_tr[1L]
    cmp_val <- levels_tr[2L]
  } else {
    if (!(reference %in% levels_tr)) {
      stop("'reference' value not found in treatment column.", call. = FALSE)
    }
    ref_val <- reference
    cmp_val <- levels_tr[levels_tr != reference][1L]
  }

  rows <- lapply(covariates, function(col_name) {
    col <- data[[col_name]]
    if (is.logical(col)) {
      x <- as.numeric(col)
      cov_type <- "binary"
    } else if (is.numeric(col)) {
      u <- unique(col[!is.na(col)])
      if (length(u) <= 2L && all(u %in% c(0, 1))) {
        cov_type <- "binary"
      } else {
        cov_type <- "continuous"
      }
      x <- as.numeric(col)
    } else {
      stop("Covariate '", col_name, "' must be numeric or logical.",
           call. = FALSE)
    }

    idx_ref <- which(!is.na(tr) & tr == ref_val & !is.na(x))
    idx_cmp <- which(!is.na(tr) & tr == cmp_val & !is.na(x))

    w_ref <- if (is.null(weights)) NULL else weights[idx_ref]
    w_cmp <- if (is.null(weights)) NULL else weights[idx_cmp]

    if (length(idx_ref) < 2L || length(idx_cmp) < 2L) {
      stop("Covariate '", col_name,
           "' needs at least 2 non-missing observations in each group.",
           call. = FALSE)
    }

    s_ref <- .wtd_mean_var(x[idx_ref], w_ref)
    s_cmp <- .wtd_mean_var(x[idx_cmp], w_cmp)

    if (cov_type == "binary") {
      v_ref <- s_ref$mean * (1 - s_ref$mean)
      v_cmp <- s_cmp$mean * (1 - s_cmp$mean)
    } else {
      v_ref <- s_ref$var
      v_cmp <- s_cmp$var
    }

    denom <- sqrt((v_ref + v_cmp) / 2)
    diff_m <- s_cmp$mean - s_ref$mean
    smd <- if (denom == 0) {
      if (diff_m == 0) 0 else sign(diff_m) * Inf
    } else {
      diff_m / denom
    }

    data.frame(
      variable = col_name,
      type = cov_type,
      mean_ref = s_ref$mean,
      sd_ref = sqrt(max(0, v_ref)),
      mean_cmp = s_cmp$mean,
      sd_cmp = sqrt(max(0, v_cmp)),
      smd = smd,
      abs_smd = abs(smd),
      balanced = is.finite(smd) && (abs(smd) < threshold),
      n_ref = length(idx_ref),
      n_cmp = length(idx_cmp),
      threshold = threshold,
      stringsAsFactors = FALSE
    )
  })

  out <- do.call(rbind, rows)
  rownames(out) <- NULL
  attr(out, "ref_level") <- as.character(ref_val)
  attr(out, "cmp_level") <- as.character(cmp_val)
  class(out) <- c("statlint_balance", "data.frame")
  out
}

#' @export
print.statlint_balance <- function(x, digits = 3L, ...) {
  cat(sprintf("Covariate Balance (comparison: %s vs reference: %s; threshold: |SMD| < %g)\n",
              attr(x, "cmp_level"), attr(x, "ref_level"), x$threshold[1L]))
  fmt <- data.frame(
    variable = x$variable,
    type = x$type,
    mean_ref = round(x$mean_ref, digits),
    mean_cmp = round(x$mean_cmp, digits),
    smd = round(x$smd, digits),
    abs_smd = round(x$abs_smd, digits),
    balanced = x$balanced,
    stringsAsFactors = FALSE
  )
  print.data.frame(fmt, row.names = FALSE, ...)
  invisible(x)
}
