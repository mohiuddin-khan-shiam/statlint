\name{format_report}
\alias{format_report}
\title{Export Statistical Tables to Markdown, LaTeX (booktabs), or APA 7th Format}
\usage{
format_report(
  x,
  format = c("markdown", "latex", "apa"),
  caption = NULL,
  label = NULL,
  digits = 3L,
  p_digits = 3L,
  booktabs = TRUE,
  note = NULL
)
}
\arguments{
\item{x}{A data frame or supported \pkg{statlint} output object.}
\item{format}{One of \code{"markdown"}, \code{"latex"}, or \code{"apa"}.}
\item{caption}{Optional table caption.}
\item{label}{Optional LaTeX label.}
\item{digits}{Decimal places for general numeric columns.}
\item{p_digits}{Decimal places for detected p-value columns.}
\item{booktabs}{Logical; use \code{booktabs} rules in LaTeX output.}
\item{note}{Optional table note.}
}
\value{
A character scalar of class \code{c("statlint_report", "character")}.
}
\description{
Formats data frames and \pkg{statlint} results into publication-ready
Markdown, LaTeX (\code{booktabs}), or APA 7th tables with proper p-value
formatting and special-character escaping.
}
\examples{
res <- wilson_ci(x = c(18, 42), n = c(25, 50))
format_report(res, format = "markdown", caption = "Model Accuracy")
}
