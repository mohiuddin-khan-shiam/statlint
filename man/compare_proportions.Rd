\name{compare_proportions}
\alias{compare_proportions}
\title{Compare Two Independent Proportions with Fisher's Exact Test}
\usage{
compare_proportions(
  x1,
  n1,
  x2,
  n2,
  conf.level = 0.95,
  alternative = c("two.sided", "less", "greater")
)
}
\arguments{
\item{x1}{Non-negative integer success count in group 1.}
\item{n1}{Positive integer trial count in group 1.}
\item{x2}{Non-negative integer success count in group 2.}
\item{n2}{Positive integer trial count in group 2.}
\item{conf.level}{Confidence level strictly in \code{(0, 1)}.}
\item{alternative}{Alternative hypothesis: \code{"two.sided"}, \code{"less"}, or \code{"greater"}.}
}
\value{
A named list of class \code{"statlint_prop_test"} containing Fisher's exact
test p-value, conditional odds ratio with CI, risk difference with Newcombe
Wilson-score CI, risk ratio, Cohen's h, and the 2x2 table.
}
\description{
Runs Fisher's exact test on two independent binomial samples with companion
effect sizes and Newcombe (1998) Wilson-score confidence limits for the risk
difference.
}
\examples{
compare_proportions(x1 = 42, n1 = 50, x2 = 30, n2 = 50)
}
