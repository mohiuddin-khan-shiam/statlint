\name{mcnemar_audit}
\alias{mcnemar_audit}
\title{McNemar Paired Binary Comparison Audit}
\usage{
mcnemar_audit(b, c, n = NULL, correct = TRUE, conf.level = 0.95, exact = FALSE)
}
\arguments{
\item{b}{Non-negative integer count of discordant pairs favoring A.}
\item{c}{Non-negative integer count of discordant pairs favoring B.}
\item{n}{Optional total paired sample size (\code{n >= b + c}).}
\item{correct}{Logical; apply Edwards continuity correction. Defaults to \code{TRUE}.}
\item{conf.level}{Confidence level strictly in \code{(0, 1)}.}
\item{exact}{Logical; use exact binomial McNemar p-value as primary \code{p_value}.}
}
\value{
A named list of class \code{"statlint_mcnemar"} containing asymptotic and
exact McNemar p-values, chi-square statistic, paired odds ratio \code{b / c}
with exact conditional CI, and optional net gain / discordant rate.
}
\description{
Tests paired binary outcomes from discordant counts \code{b} and \code{c}.
Clamps \code{max(0, |b - c| - 1)} when continuity-corrected so that
\code{b == c} yields \code{statistic = 0} and \code{p_value = 1}.
}
\examples{
mcnemar_audit(b = 18, c = 6, n = 200)
}
