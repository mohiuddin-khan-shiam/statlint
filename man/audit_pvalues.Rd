\name{audit_pvalues}
\alias{audit_pvalues}
\title{Audit Reported P-Values for Formatting and Statistical Consistency}
\usage{
audit_pvalues(
  df,
  p_col = "p",
  stat_col = "stat",
  test_col = "test",
  df1_col = "df1",
  df2_col = "df2",
  two_sided = TRUE,
  alpha = 0.05,
  tol = 0.01
)
}
\arguments{
\item{df}{Data frame of reported statistical results.}
\item{p_col}{Column name with reported p-values (numeric or character).}
\item{stat_col}{Optional column name with test statistics.}
\item{test_col}{Optional column name with test types (\code{t}, \code{z}, \code{chi2}/\code{chisq}/\code{x2}, \code{f}).}
\item{df1_col}{Optional column name with primary/numerator degrees of freedom.}
\item{df2_col}{Optional column name with denominator degrees of freedom.}
\item{two_sided}{Logical; compute two-sided p-values for \code{t} and \code{z}.}
\item{alpha}{Significance level for detecting decision errors. Defaults to \code{0.05}.}
\item{tol}{Fallback tolerance when rounding precision is unavailable.}
}
\value{
A data frame of class \code{c("statlint_pvalue_audit", "data.frame")} with
recomputed p-values, status, flags, and diagnostic notes.
}
\description{
Recomputes exact p-values from reported statistics and degrees of freedom,
flags \code{p = 0.000} and out-of-range formatting errors, and detects
rounding inconsistencies and decision errors.
}
\examples{
tbl <- data.frame(
  test = c("t", "chi2", "t"),
  stat = c(2.10, 14.2, 1.50),
  df1 = c(30, 1, 20),
  p = c("0.044", "0.000", "0.032"),
  stringsAsFactors = FALSE
)
audit_pvalues(tbl)
}
