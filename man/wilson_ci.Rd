\name{wilson_ci}
\alias{wilson_ci}
\title{Wilson Score Confidence Interval for Binomial Proportions}
\usage{
wilson_ci(x, n, conf.level = 0.95)
}
\arguments{
\item{x}{Non-negative integer vector of success counts.}
\item{n}{Positive integer vector of trial counts (recycled if length 1).}
\item{conf.level}{Confidence level strictly in \code{(0, 1)}. Defaults to \code{0.95}.}
}
\value{
A data frame of class \code{c("statlint_wilson", "data.frame")} with columns
\code{x}, \code{n}, \code{estimate}, \code{center}, \code{lower},
\code{upper}, \code{width}, and \code{conf.level}.
}
\description{
Computes Wilson (1927) score confidence intervals without continuity
correction, remaining strictly within \code{[0, 1]} even at boundary counts.
}
\references{
Wilson, E. B. (1927). Probable inference, the law of succession, and
statistical inference. \emph{Journal of the American Statistical Association},
22(158), 209--212.
}
\examples{
wilson_ci(x = c(0, 15, 50, 10), n = c(10, 20, 100, 10))
}
