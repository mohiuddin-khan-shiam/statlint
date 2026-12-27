#' Compare Two Independent Proportions with Fisher's Exact Test
#'
#' Runs Fisher's exact test on a 2x2 contingency table built from two
#' independent binomial samples and reports the conditional odds ratio, risk
#' difference with Newcombe (1998) Wilson-score confidence interval, risk ratio,
#' and Cohen's h effect size.
#'
#' @param x1 Non-negative integer success count in group 1.
#' @param n1 Positive integer trial count in group 1.
#' @param x2 Non-negative integer success count in group 2.
#' @param n2 Positive integer trial count in group 2.
#' @param conf.level Confidence level strictly in \code{(0, 1)}.
#' @param alternative Alternative hypothesis passed to \code{stats::fisher.test};
#'   one of \code{"two.sided"}, \code{"less"}, or \code{"greater"}.
#'
#' @return An object of class \code{"statlint_prop_test"} (a named list)
#'   containing proportions, \code{risk_diff}, Newcombe CI bounds
#'   (\code{diff_ci_lower}, \code{diff_ci_upper}), \code{risk_ratio},
#'   \code{odds_ratio}, Fisher CI bounds (\code{or_ci_lower},
#'   \code{or_ci_upper}), \code{cohens_h}, \code{p_value}, \code{alternative},
#'   \code{conf.level}, and the underlying \code{table}.
#'
#' @references
#' Newcombe, R. G. (1998). Interval estimation for the difference between
#' independent proportions: Comparison of eleven methods. \emph{Statistics in
#' Medicine}, 17(8), 873--890.
#'
#' @examples
#' compare_proportions(x1 = 42, n1 = 50, x2 = 30, n2 = 50)
#'
#' @export
compare_proportions <- function(x1, n1, x2, n2,
                                conf.level = 0.95,
                                alternative = c("two.sided", "less", "greater")) {
  conf.level <- .check_conf_level(conf.level)
  alternative <- match.arg(alternative)

  vals <- c(x1 = x1, n1 = n1, x2 = x2, n2 = n2)
  if (!is.numeric(vals) || length(vals) != 4L ||
      anyNA(vals) || any(!is.finite(vals)) || any(vals != floor(vals))) {
    stop("'x1', 'n1', 'x2', and 'n2' must be single finite integers.",
         call. = FALSE)
  }
  if (n1 <= 0 || n2 <= 0) {
    stop("'n1' and 'n2' must be strictly positive.", call. = FALSE)
  }
  if (x1 < 0 || x1 > n1 || x2 < 0 || x2 > n2) {
    stop("Counts must satisfy 0 <= x1 <= n1 and 0 <= x2 <= n2.", call. = FALSE)
  }

  tbl <- matrix(
    c(x1, n1 - x1, x2, n2 - x2),
    nrow = 2L,
    byrow = TRUE,
    dimnames = list(c("group1", "group2"), c("success", "failure"))
  )

  ft <- stats::fisher.test(tbl, alternative = alternative, conf.level = conf.level)

  p1 <- as.numeric(x1) / as.numeric(n1)
  p2 <- as.numeric(x2) / as.numeric(n2)
  rd <- p1 - p2

  w1 <- .wilson_core(p1, as.numeric(n1), conf.level)
  w2 <- .wilson_core(p2, as.numeric(n2), conf.level)
  diff_lo <- max(-1, rd - sqrt((p1 - w1$lower)^2 + (w2$upper - p2)^2))
  diff_hi <- min(1, rd + sqrt((w1$upper - p1)^2 + (p2 - w2$lower)^2))

  rr <- if (p2 == 0) {
    if (p1 == 0) NA_real_ else Inf
  } else {
    p1 / p2
  }

  cohens_h <- 2 * asin(sqrt(p1)) - 2 * asin(sqrt(p2))

  out <- list(
    x1 = as.numeric(x1),
    n1 = as.numeric(n1),
    x2 = as.numeric(x2),
    n2 = as.numeric(n2),
    prop1 = p1,
    prop2 = p2,
    risk_diff = rd,
    diff_ci_lower = diff_lo,
    diff_ci_upper = diff_hi,
    risk_ratio = rr,
    odds_ratio = unname(as.numeric(ft$estimate)),
    or_ci_lower = unname(as.numeric(ft$conf.int[1L])),
    or_ci_upper = unname(as.numeric(ft$conf.int[2L])),
    cohens_h = cohens_h,
    p_value = unname(as.numeric(ft$p.value)),
    alternative = alternative,
    conf.level = conf.level,
    method = "Fisher's exact test (with Newcombe Wilson-score diff CI)",
    table = tbl
  )
  class(out) <- "statlint_prop_test"
  out
}

#' @export
print.statlint_prop_test <- function(x, digits = 4L, ...) {
  cat(x$method, "\n", sep = "")
  cat(sprintf("  Group 1: %g/%g (%.4f) | Group 2: %g/%g (%.4f)\n",
              x$x1, x$n1, x$prop1, x$x2, x$n2, x$prop2))
  cat(sprintf("  Risk diff: %.*f (%g%% Newcombe CI [%.*f, %.*f])\n",
              digits, x$risk_diff, x$conf.level * 100,
              digits, x$diff_ci_lower, digits, x$diff_ci_upper))
  cat(sprintf("  Conditional OR: %.*f (%g%% CI [%.*f, %.*f])\n",
              digits, x$odds_ratio, x$conf.level * 100,
              digits, x$or_ci_lower, digits, x$or_ci_upper))
  cat(sprintf("  Risk ratio: %.*f | Cohen's h: %.*f | p = %.4g\n",
              digits, x$risk_ratio, digits, x$cohens_h, x$p_value))
  invisible(x)
}

#' McNemar Paired Binary Comparison Audit
#'
#' Evaluates paired binary outcomes (such as two models evaluated on the exact
#' same benchmark items) from discordant pair counts \code{b} (A correct, B
#' incorrect) and \code{c} (A incorrect, B correct). Computes both the
#' asymptotic chi-square McNemar statistic (with optional Edwards continuity
#' correction) and the exact two-sided binomial McNemar p-value, together with
#' the paired odds ratio \code{b / c} and its exact conditional confidence
#' interval.
#'
#' Note: When \code{correct = TRUE} and \code{|b - c| <= 1}, this function
#' clamps the numerator via \code{max(0, |b - c| - 1)^2} so that tied
#' discordant counts (\code{b == c}) cleanly yield \code{statistic = 0} and
#' \code{p_value = 1}.
#'
#' @param b Non-negative integer count of discordant pairs favoring A.
#' @param c Non-negative integer count of discordant pairs favoring B.
#' @param n Optional total number of paired items (must satisfy
#'   \code{n >= b + c}). When supplied, \code{net_gain = (b - c) / n} and
#'   \code{discordant_rate = (b + c) / n} are computed.
#' @param correct Logical; apply Edwards continuity correction to the
#'   chi-square statistic. Defaults to \code{TRUE}.
#' @param conf.level Confidence level strictly in \code{(0, 1)}.
#' @param exact Logical; if \code{TRUE}, report the exact binomial test p-value
#'   as the primary \code{p_value}. Defaults to \code{FALSE}.
#'
#' @return An object of class \code{"statlint_mcnemar"}.
#'
#' @examples
#' mcnemar_audit(b = 18, c = 6, n = 200)
#' mcnemar_audit(b = 8, c = 2, n = 100, exact = TRUE)
#'
#' @export
mcnemar_audit <- function(b, c, n = NULL, correct = TRUE,
                          conf.level = 0.95, exact = FALSE) {
  conf.level <- .check_conf_level(conf.level)

  if (!is.numeric(b) || length(b) != 1L || is.na(b) || !is.finite(b) ||
      b < 0 || b != floor(b)) {
    stop("'b' must be a single non-negative integer.", call. = FALSE)
  }
  if (!is.numeric(c) || length(c) != 1L || is.na(c) || !is.finite(c) ||
      c < 0 || c != floor(c)) {
    stop("'c' must be a single non-negative integer.", call. = FALSE)
  }
  if (!is.null(n)) {
    if (!is.numeric(n) || length(n) != 1L || is.na(n) || !is.finite(n) ||
        n < (b + c) || n != floor(n)) {
      stop("'n' must be a single integer >= b + c.", call. = FALSE)
    }
    n <- as.numeric(n)
  }
  if (!is.logical(correct) || length(correct) != 1L || is.na(correct)) {
    stop("'correct' must be TRUE or FALSE.", call. = FALSE)
  }
  if (!is.logical(exact) || length(exact) != 1L || is.na(exact)) {
    stop("'exact' must be TRUE or FALSE.", call. = FALSE)
  }

  b <- as.numeric(b)
  c <- as.numeric(c)
  discordant <- b + c

  if (discordant == 0) {
    chi2 <- 0
    asymp_p <- 1
    exact_p <- 1
    or_val <- NA_real_
    or_lo <- NA_real_
    or_hi <- NA_real_
    note <- "No discordant pairs; both systems agree on all items."
  } else {
    num <- if (correct) max(0, abs(b - c) - 1) else abs(b - c)
    chi2 <- (num * num) / discordant
    asymp_p <- stats::pchisq(chi2, df = 1, lower.tail = FALSE)

    bt <- stats::binom.test(x = b, n = discordant, p = 0.5,
                            conf.level = conf.level)
    exact_p <- unname(as.numeric(bt$p.value))

    or_val <- if (c == 0) Inf else b / c
    p_lo <- unname(as.numeric(bt$conf.int[1L]))
    p_hi <- unname(as.numeric(bt$conf.int[2L]))
    or_lo <- if (p_lo >= 1) Inf else p_lo / (1 - p_lo)
    or_hi <- if (p_hi >= 1) Inf else p_hi / (1 - p_hi)

    note <- if (discordant < 25) {
      "Small discordant count (b + c < 25); prefer exact_p_value."
    } else {
      ""
    }
  }

  primary_p <- if (exact) exact_p else asymp_p
  net_gain <- if (!is.null(n) && n > 0) (b - c) / n else NA_real_
  disc_rate <- if (!is.null(n) && n > 0) discordant / n else NA_real_

  out <- list(
    b = b,
    c = c,
    discordant = discordant,
    n = if (is.null(n)) NA_real_ else n,
    net_gain = net_gain,
    discordant_rate = disc_rate,
    statistic = chi2,
    df = 1L,
    asymp_p_value = asymp_p,
    exact_p_value = exact_p,
    p_value = primary_p,
    odds_ratio = or_val,
    or_ci_lower = or_lo,
    or_ci_upper = or_hi,
    correct = correct,
    exact = exact,
    conf.level = conf.level,
    note = note,
    method = if (exact) {
      "Exact McNemar test (two-sided binomial)"
    } else if (correct) {
      "McNemar chi-square test (Edwards continuity-corrected)"
    } else {
      "McNemar chi-square test (uncorrected)"
    }
  )
  class(out) <- "statlint_mcnemar"
  out
}

#' @export
print.statlint_mcnemar <- function(x, digits = 4L, ...) {
  cat(x$method, "\n", sep = "")
  cat(sprintf("  Discordant pairs: b = %g, c = %g (b + c = %g)\n",
              x$b, x$c, x$discordant))
  if (!is.na(x$n)) {
    cat(sprintf("  Total n: %g | Net gain: %.*f | Discordant rate: %.*f\n",
                x$n, digits, x$net_gain, digits, x$discordant_rate))
  }
  cat(sprintf("  chi2(1) = %.*f | asymp p = %.4g | exact p = %.4g\n",
              digits, x$statistic, x$asymp_p_value, x$exact_p_value))
  cat(sprintf("  Paired OR (b/c): %.*f (%g%% exact CI [%.*f, %.*f])\n",
              digits, x$odds_ratio, x$conf.level * 100,
              digits, x$or_ci_lower, digits, x$or_ci_upper))
  if (nzchar(x$note)) {
    cat("  Note: ", x$note, "\n", sep = "")
  }
  invisible(x)
}
