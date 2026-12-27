\name{noise_floor}
\alias{noise_floor}
\title{Benchmark Leaderboard Noise Floor and Minimum Detectable Effect}
\usage{
noise_floor(
  n,
  p = 0.5,
  conf.level = 0.95,
  power = 0.8,
  alpha = 0.05,
  discordance = NULL
)
}
\arguments{
\item{n}{Positive integer vector of benchmark item counts.}
\item{p}{Baseline proportion in \code{[0, 1]}. Defaults to \code{0.5}.}
\item{conf.level}{Confidence level for Wilson half-width. Defaults to \code{0.95}.}
\item{power}{Target statistical power strictly in \code{(0, 1)}. Defaults to \code{0.80}.}
\item{alpha}{Two-sided significance level strictly in \code{(0, 1)}. Defaults to \code{0.05}.}
\item{discordance}{Optional expected paired discordant rate \code{(b + c) / n}.}
}
\value{
A data frame of class \code{c("statlint_noise_floor", "data.frame")} with
standard error, Wilson half-width, independent and optional paired MDEs, and
approximate sample size for a 1 percentage-point independent MDE.
}
\description{
Estimates sampling uncertainty and minimum detectable accuracy differences
for fixed-size evaluation benchmarks.
}
\examples{
noise_floor(n = c(100, 500, 1000), p = 0.75, discordance = 0.10)
}
