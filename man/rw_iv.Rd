\name{rw_iv}
\alias{rw_iv}
\title{Two-stage least squares model specification for rwolf2}
\usage{
rw_iv(formula, robust = FALSE)
}
\arguments{
\item{formula}{An IV formula of the form \code{y ~ regressors | instruments}.}
\item{robust}{Use HC1 robust standard errors.}
}
\description{
Creates a two-stage least squares model specification for \code{rwolf2()}.
Include exogenous controls on both sides of the vertical bar.
}
\value{A model specification object.}
\examples{
rw_iv(y ~ x + control | z + control)
rw_iv(y ~ x + control | z + control, robust = TRUE)
}
