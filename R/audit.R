#' Parse a reported p-value string into numeric value, comparator, and rounding half-width
#' @keywords internal
#' @noRd
.parse_reported_p <- function(val) {
  if (is.null(val) || length(val) != 1L || is.na(val)) {
    return(list(raw = NA_character_, op = NA_character_, num = NA_real_,
                half_ulp = NA_real_, is_zero_fmt = FALSE))
  }
  raw <- trimws(as.character(val))
  if (!nzchar(raw)) {
    return(list(raw = raw, op = NA_character_, num = NA_real_,
                half_ulp = NA_real_, is_zero_fmt = FALSE))
  }

  # Strip optional leading "p" / "P" prefix
  s <- sub("^[pP]\\s*", "", raw)
  op <- "="
  if (grepl("^<=", s)) {
    op <- "<="
    s <- trimws(sub("^<=", "", s))
  } else if (grepl("^>=", s)) {
    op <- ">="
    s <- trimws(sub("^>=", "", s))
  } else if (grepl("^<", s)) {
    op <- "<"
    s <- trimws(sub("^<", "", s))
  } else if (grepl("^>", s)) {
    op <- ">"
    s <- trimws(sub("^>", "", s))
  } else if (grepl("^=", s)) {
    op <- "="
    s <- trimws(sub("^=", "", s))
  }

  num <- suppressWarnings(as.numeric(s))
  if (is.na(num) || !is.finite(num)) {
    return(list(raw = raw, op = op, num = NA_real_,
                half_ulp = NA_real_, is_zero_fmt = FALSE))
  }

  # Detect literal zero formatting such as "0", "0.00", "0.000", ".000"
  is_zero_fmt <- (op == "=" && num == 0)

  # Determine decimal rounding half-width from printed representation
  half_ulp <- NA_real_
  if (!grepl("[eE]", s)) {
    if (grepl("\\.", s)) {
      dec_part <- sub("^.*\\.", "", s)
      half_ulp <- 0.5 * 10^(-nchar(dec_part))
    } else {
      half_ulp <- 0.5
    }
  }

  list(raw = raw, op = op, num = num, half_ulp = half_ulp,
       is_zero_fmt = is_zero_fmt)
}

#' Audit Reported P-Values for Formatting and Statistical Consistency
#'
#' Recomputes exact p-values from reported test statistics and degrees of
#' freedom (\code{t}, \code{z}, \code{chi2}/\code{chisq}/\code{x2}, and
#' \code{F} tests), verifies consistency within the reported rounding interval
#' (or tolerance \code{tol}), detects decision errors crossing \code{alpha},
#' and flags invalid formatting such as \code{p = 0.000} or out-of-range values.
#'
#' @param df A data frame of reported statistical results.
#' @param p_col Column name containing reported p-values (numeric or character
#'   strings such as \code{"< .001"} or \code{"0.000"}).
#' @param stat_col Optional column name containing test statistics.
#' @param test_col Optional column name containing test types (\code{"t"},
#'   \code{"z"}, \code{"chi2"}, \code{"chisq"}, \code{"x2"}, or \code{"f"}).
#' @param df1_col Optional column name containing numerator/primary degrees of
#'   freedom.
#' @param df2_col Optional column name containing denominator degrees of freedom
#'   (required for \code{"f"} tests).
#' @param two_sided Logical; compute two-sided p-values for symmetric tests
#'   (\code{t} and \code{z}). Defaults to \code{TRUE}.
#' @param alpha Significance threshold used to flag decision errors where
#'   reported and recomputed p-values lie on opposite sides. Defaults to
#'   \code{0.05}.
#' @param tol Fallback absolute tolerance used when reported p-values are given
#'   in scientific notation or numeric vectors without explicit rounding precision.
#'   Defaults to \code{0.01}.
#'
#' @return A data frame of class \code{c("statlint_pvalue_audit", "data.frame")}
#'   with columns \code{row}, \code{test}, \code{stat}, \code{df1}, \code{df2},
#'   \code{reported}, \code{reported_num}, \code{computed_p}, \code{abs_diff},
#'   \code{status}, \code{flags}, and \code{note}.
#'
#' @examples
#' tbl <- data.frame(
#'   test = c("t", "chi2", "t", "f"),
#'   stat = c(2.10, 14.2, 1.50, 4.10),
#'   df1 = c(30, 1, 20, 2),
#'   df2 = c(NA, NA, NA, 40),
#'   p = c("0.044", "0.000", "0.032", "0.024"),
#'   stringsAsFactors = FALSE
#' )
#' audit_pvalues(tbl)
#'
#' @export
audit_pvalues <- function(df, p_col = "p", stat_col = "stat",
                          test_col = "test", df1_col = "df1", df2_col = "df2",
                          two_sided = TRUE, alpha = 0.05, tol = 0.01) {
  if (!is.data.frame(df)) {
    stop("'df' must be a data frame.", call. = FALSE)
  }
  if (!(p_col %in% names(df))) {
    stop("Column '", p_col, "' not found in 'df'.", call. = FALSE)
  }
  if (!is.numeric(alpha) || length(alpha) != 1L || alpha <= 0 || alpha >= 1) {
    stop("'alpha' must be a single number strictly between 0 and 1.",
         call. = FALSE)
  }
  if (!is.numeric(tol) || length(tol) != 1L || tol < 0) {
    stop("'tol' must be a single non-negative number.", call. = FALSE)
  }

  has_stat <- !is.null(stat_col) && (stat_col %in% names(df))
  has_test <- !is.null(test_col) && (test_col %in% names(df))
  has_df1 <- !is.null(df1_col) && (df1_col %in% names(df))
  has_df2 <- !is.null(df2_col) && (df2_col %in% names(df))

  p_is_char <- is.character(df[[p_col]]) || is.factor(df[[p_col]])

  rows <- lapply(seq_len(nrow(df)), function(i) {
    parsed <- .parse_reported_p(df[[p_col]][i])
    # Avoid assuming decimal rounding half-width from raw float printouts
    if (!p_is_char) {
      parsed$half_ulp <- NA_real_
    }

    t_type <- if (has_test) tolower(trimws(as.character(df[[test_col]][i]))) else NA_character_
    stat_v <- if (has_stat) suppressWarnings(as.numeric(df[[stat_col]][i])) else NA_real_
    df1_v <- if (has_df1) suppressWarnings(as.numeric(df[[df1_col]][i])) else NA_real_
    df2_v <- if (has_df2) suppressWarnings(as.numeric(df[[df2_col]][i])) else NA_real_

    flags <- character(0)
    notes <- character(0)
    comp_p <- NA_real_
    abs_diff <- NA_real_
    status <- "OK"

    if (is.na(parsed$num)) {
      flags <- c(flags, "UNPARSEABLE_P")
      notes <- c(notes, "Reported p-value could not be parsed.")
      status <- "FORMAT_ERROR"
    } else {
      if (parsed$num < 0 || parsed$num > 1) {
        flags <- c(flags, "OUT_OF_RANGE")
        notes <- c(notes, "Reported p-value lies outside [0, 1].")
        status <- "FORMAT_ERROR"
      }
      if (isTRUE(parsed$is_zero_fmt)) {
        flags <- c(flags, "ZERO_PVALUE")
        notes <- c(notes, "Avoid reporting p = 0 / 0.000; use p < .001.")
        status <- "FORMAT_ERROR"
      }
    }

    can_recompute <- !is.na(t_type) && nzchar(t_type) && !is.na(stat_v) && is.finite(stat_v)
    if (can_recompute) {
      if (t_type == "t") {
        if (is.na(df1_v) || !is.finite(df1_v) || df1_v <= 0) {
          flags <- c(flags, "INVALID_DF")
          notes <- c(notes, "t-test requires df1 > 0.")
          if (status == "OK") status <- "SKIPPED"
        } else {
          tail_p <- stats::pt(-abs(stat_v), df = df1_v)
          comp_p <- if (two_sided) 2 * tail_p else tail_p
        }
      } else if (t_type == "z") {
        tail_p <- stats::pnorm(-abs(stat_v))
        comp_p <- if (two_sided) 2 * tail_p else tail_p
      } else if (t_type %in% c("chi2", "chisq", "x2")) {
        if (stat_v < 0 || is.na(df1_v) || !is.finite(df1_v) || df1_v <= 0) {
          flags <- c(flags, "INVALID_STAT")
          notes <- c(notes, "Chi-square test requires stat >= 0 and df1 > 0.")
          if (status == "OK") status <- "SKIPPED"
        } else {
          comp_p <- stats::pchisq(stat_v, df = df1_v, lower.tail = FALSE)
        }
      } else if (t_type == "f") {
        if (stat_v < 0 || is.na(df1_v) || !is.finite(df1_v) || df1_v <= 0 ||
            is.na(df2_v) || !is.finite(df2_v) || df2_v <= 0) {
          flags <- c(flags, "INVALID_STAT")
          notes <- c(notes, "F-test requires stat >= 0, df1 > 0, and df2 > 0.")
          if (status == "OK") status <- "SKIPPED"
        } else {
          comp_p <- stats::pf(stat_v, df1 = df1_v, df2 = df2_v, lower.tail = FALSE)
        }
      } else {
        flags <- c(flags, "UNSUPPORTED_TEST")
        notes <- c(notes, paste0("Unsupported test type: ", t_type))
        if (status == "OK") status <- "SKIPPED"
      }
    }

    if (!is.na(comp_p) && !is.na(parsed$num) &&
        !(parsed$num < 0 || parsed$num > 1)) {
      abs_diff <- abs(parsed$num - comp_p)
      consistent <- TRUE
      if (parsed$op == "<") {
        consistent <- comp_p < parsed$num
      } else if (parsed$op == "<=") {
        consistent <- comp_p <= parsed$num
      } else if (parsed$op == ">") {
        consistent <- comp_p > parsed$num
      } else if (parsed$op == ">=") {
        consistent <- comp_p >= parsed$num
      } else if (!is.na(parsed$half_ulp)) {
        consistent <- (abs_diff <= parsed$half_ulp + 1e-12)
      } else {
        consistent <- (abs_diff <= tol)
      }

      if (!consistent) {
        rep_sig <- if (parsed$op %in% c("<", "<=")) {
          parsed$num <= alpha
        } else if (parsed$op %in% c(">", ">=")) {
          FALSE
        } else {
          parsed$num < alpha
        }
        comp_sig <- comp_p < alpha

        if (rep_sig != comp_sig) {
          flags <- c(flags, "DECISION_ERROR")
          notes <- c(notes, sprintf(
            "Decision error at alpha=%.3g: reported %s vs computed %.4g.",
            alpha, parsed$raw, comp_p
          ))
          status <- "DECISION_ERROR"
        } else {
          flags <- c(flags, "INCONSISTENT")
          notes <- c(notes, sprintf(
            "Inconsistent p-value: reported %s vs computed %.4g.",
            parsed$raw, comp_p
          ))
          if (status == "OK") status <- "INCONSISTENT"
        }
      }
    }

    data.frame(
      row = i,
      test = if (is.na(t_type)) NA_character_ else t_type,
      stat = stat_v,
      df1 = df1_v,
      df2 = df2_v,
      reported = parsed$raw,
      reported_num = parsed$num,
      computed_p = comp_p,
      abs_diff = abs_diff,
      status = status,
      flags = if (length(flags) == 0L) "" else paste(flags, collapse = ";"),
      note = paste(notes, collapse = " "),
      stringsAsFactors = FALSE
    )
  })

  out <- do.call(rbind, rows)
  rownames(out) <- NULL
  class(out) <- c("statlint_pvalue_audit", "data.frame")
  out
}

#' @export
print.statlint_pvalue_audit <- function(x, digits = 4L, ...) {
  n_ok <- sum(x$status == "OK")
  n_bad <- sum(x$status %in% c("INCONSISTENT", "DECISION_ERROR", "FORMAT_ERROR"))
  cat(sprintf("P-value Audit: %d rows (%d OK, %d flagged)\n",
              nrow(x), n_ok, n_bad))
  fmt <- data.frame(
    row = x$row,
    test = x$test,
    stat = round(x$stat, 3L),
    reported = x$reported,
    computed_p = round(x$computed_p, digits),
    status = x$status,
    flags = x$flags,
    stringsAsFactors = FALSE
  )
  print.data.frame(fmt, row.names = FALSE, ...)
  invisible(x)
}

#' Benchmark Leaderboard Noise Floor and Minimum Detectable Effect
#'
#' Estimates binomial sampling uncertainty and approximate Minimum Detectable
#' Effects (MDEs) for evaluation benchmarks of size \code{n} at baseline
#' accuracy \code{p}. Reports the Wilson score half-width, standard error,
#' independent two-sample MDE (normal approximation), optional paired McNemar
#' MDE (given discordant pair rate \code{discordance}), and approximate sample
#' size needed to detect a 1 percentage-point independent difference.
#'
#' @param n Positive integer vector of benchmark item counts.
#' @param p Baseline accuracy/proportion in \code{(0, 1)} (or \code{[0, 1]}).
#'   Defaults to \code{0.5}.
#' @param conf.level Confidence level for the Wilson half-width; strictly in
#'   \code{(0, 1)}. Defaults to \code{0.95}.
#' @param power Target statistical power strictly in \code{(0, 1)}. Defaults
#'   to \code{0.80}.
#' @param alpha Two-sided significance level strictly in \code{(0, 1)}. Defaults
#'   to \code{0.05}.
#' @param discordance Optional numeric scalar or vector giving expected paired
#'   discordant rate \code{(b + c) / n} in \code{[0, 1]}. When supplied,
#'   \code{mde_paired} is computed.
#'
#' @return A data frame of class \code{c("statlint_noise_floor", "data.frame")}.
#'
#' @examples
#' noise_floor(n = c(100, 500, 1000, 5000), p = 0.75, discordance = 0.10)
#'
#' @export
noise_floor <- function(n, p = 0.5, conf.level = 0.95, power = 0.80,
                        alpha = 0.05, discordance = NULL) {
  conf.level <- .check_conf_level(conf.level)
  power <- .check_conf_level(power)
  alpha <- .check_conf_level(alpha)

  if (!is.numeric(n) || length(n) == 0L || anyNA(n) || any(!is.finite(n)) ||
      any(n <= 0) || any(n != floor(n))) {
    stop("'n' must be a non-empty vector of positive integers.", call. = FALSE)
  }
  if (!is.numeric(p) || length(p) == 0L || anyNA(p) || any(!is.finite(p)) ||
      any(p < 0) || any(p > 1)) {
    stop("'p' must be a non-empty numeric vector in [0, 1].", call. = FALSE)
  }

  ln <- length(n)
  lp <- length(p)
  if (ln != lp) {
    if (ln == 1L) n <- rep(n, lp)
    else if (lp == 1L) p <- rep(p, ln)
    else stop("'n' and 'p' must have the same length (or length 1).", call. = FALSE)
  }
  len <- length(n)

  if (is.null(discordance)) {
    disc <- rep(NA_real_, len)
  } else {
    if (!is.numeric(discordance) || anyNA(discordance) ||
        any(!is.finite(discordance)) || any(discordance < 0) ||
        any(discordance > 1)) {
      stop("'discordance' must be a numeric vector in [0, 1].", call. = FALSE)
    }
    if (length(discordance) == 1L) {
      disc <- rep(discordance, len)
    } else if (length(discordance) == len) {
      disc <- discordance
    } else {
      stop("'discordance' must have length 1 or match length(n).", call. = FALSE)
    }
  }

  core <- .wilson_core(p, as.numeric(n), conf.level)
  se_prop <- sqrt((p * (1 - p)) / as.numeric(n))
  z_alpha <- stats::qnorm(1 - alpha / 2)
  z_beta <- stats::qnorm(power)
  mde_ind <- pmin(1, (z_alpha + z_beta) * sqrt((2 * p * (1 - p)) / as.numeric(n)))
  mde_paired <- ifelse(
    is.na(disc),
    NA_real_,
    pmin(1, (z_alpha + z_beta) * sqrt(disc / as.numeric(n)))
  )
  n_for_1pp <- ifelse(
    p == 0 | p == 1,
    0,
    ceiling(2 * p * (1 - p) * ((z_alpha + z_beta) / 0.01)^2)
  )

  out <- data.frame(
    n = as.numeric(n),
    p = as.numeric(p),
    se_prop = se_prop,
    wilson_half_width = core$half,
    ci_lower = core$lower,
    ci_upper = core$upper,
    mde_two_sample = mde_ind,
    discordance = disc,
    mde_paired = mde_paired,
    n_for_1pp_mde = n_for_1pp,
    stringsAsFactors = FALSE
  )
  class(out) <- c("statlint_noise_floor", "data.frame")
  out
}

#' @export
print.statlint_noise_floor <- function(x, digits = 4L, ...) {
  fmt <- data.frame(
    n = x$n,
    p = round(x$p, 3L),
    wilson_hw = round(x$wilson_half_width, digits),
    mde_ind = round(x$mde_two_sample, digits),
    mde_paired = round(x$mde_paired, digits),
    n_for_1pp = x$n_for_1pp_mde,
    stringsAsFactors = FALSE
  )
  print.data.frame(fmt, row.names = FALSE, ...)
  invisible(x)
}
