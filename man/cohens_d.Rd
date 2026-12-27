\name{cohens_d}
\alias{cohens_d}
\title{Standardized Mean Difference: Cohen's d and Hedges' g}
\usage{
cohens_d(x, y, paired = FALSE, hedges = TRUE, conf.level = 0.95, na.rm = TRUE)
}
\arguments{
\item{x}{Numeric vector for group 1.}
\item{y}{Numeric vector for group 2.}
\item{paired}{Logical; compute paired \code{d_z} / \code{g_z}. Defaults to \code{FALSE}.}
\item{hedges}{Logical; apply exact Hedges (1981) correction factor \code{J(df)}.}
\item{conf.level}{Confidence level strictly in \code{(0, 1)}.}
\item{na.rm}{Logical; remove missing values before computation.}
}
\value{
A named list of class \code{"statlint_effect_size"} with Cohen's d, Hedges' g,
correction factor \code{J(df)}, approximate Hedges-Olkin SE, and CI bounds.
}
\description{
Computes standardized mean differences for independent or paired samples with
optional exact Hedges (1981) small-sample bias correction.
}
\examples{
cohens_d(c(1.2, 2.3, 1.9, 2.5, 2.1), c(0.8, 1.1, 1.0, 1.3, 0.9))
}
