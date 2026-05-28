\name{rw_lm}
\alias{rw_lm}
\title{OLS model specification for rwolf2}
\usage{
rw_lm(formula, robust = FALSE)
}
\arguments{
\item{formula}{A standard R model formula.}
\item{robust}{Use HC1 robust standard errors.}
}
\description{
Creates an OLS model specification for \code{rwolf2()}.
}
\value{A model specification object.}
\examples{
rw_lm(mpg ~ wt + hp)
rw_lm(mpg ~ wt + hp, robust = TRUE)
}
