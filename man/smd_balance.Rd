\name{smd_balance}
\alias{smd_balance}
\title{Covariate Standardized Mean Difference (SMD) Balance Table}
\usage{
smd_balance(
  data,
  treat,
  covariates,
  threshold = 0.1,
  weights = NULL,
  reference = NULL
)
}
\arguments{
\item{data}{Data frame containing the grouping column and covariates.}
\item{treat}{Character scalar naming the two-level grouping column.}
\item{covariates}{Character vector of numeric or logical covariate columns.}
\item{threshold}{Balance threshold on \code{abs(smd)}. Defaults to \code{0.1}.}
\item{weights}{Optional non-negative observation weights of length \code{nrow(data)}.}
\item{reference}{Optional level of \code{treat} used as reference group.}
}
\value{
A data frame of class \code{c("statlint_balance", "data.frame")} containing
Austin (2009) SMDs and balance flags for each covariate.
}
\description{
Computes unweighted or reliability-weighted Austin (2009) standardized mean
differences for continuous and binary baseline covariates.
}
\examples{
df <- data.frame(
  treat = c(0, 0, 0, 0, 1, 1, 1, 1),
  age = c(40, 42, 39, 41, 41, 43, 40, 42),
  smoker = c(0, 1, 0, 0, 0, 1, 1, 0)
)
smd_balance(df, treat = "treat", covariates = c("age", "smoker"))
}
