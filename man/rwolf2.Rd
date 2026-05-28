\name{rwolf2}
\alias{rwolf2}
\alias{print.rwolf2}
\alias{plot.rwolf2}
\alias{as.data.frame.rwolf2}
\title{Romano-Wolf stepdown p-values}
\usage{
rwolf2(models, indepvars, data, reps = 100L, seed = NULL,
  nulls = NULL, onesided = c("two-sided", "positive", "negative"),
  strata = NULL, cluster = NULL, idcluster = NULL, usevalid = FALSE,
  noplusone = FALSE, holm = FALSE, keep_boot = TRUE, verbose = FALSE)
}
\arguments{
\item{models}{List of model specifications from \code{rw_lm()} or \code{rw_iv()},
or fitted \code{fixest::feols()} objects.}
\item{indepvars}{List of coefficient names to correct, one character vector per model.}
\item{data}{Data frame used for all models and bootstrap resamples.}
\item{reps}{Number of bootstrap resamples.}
\item{seed}{Optional R random seed.}
\item{nulls}{Optional null values, one per tested coefficient. Defaults to zero.}
\item{onesided}{Two-sided, positive one-sided, or negative one-sided test.}
\item{strata}{Optional column names for stratified resampling.}
\item{cluster}{Optional column names for clustered resampling.}
\item{idcluster}{Optional new bootstrap cluster ID column. This is useful when
cluster-resampling models whose standard errors are also clustered, such as
\code{feols(..., vcov = ~id)}.}
\item{usevalid}{Drop bootstrap rows with invalid studentized statistics.}
\item{noplusone}{Disable the plus-one p-value adjustment.}
\item{holm}{Include Holm p-values.}
\item{keep_boot}{Store bootstrap estimates and studentized statistics.}
\item{verbose}{Emit progress messages.}
}
\description{
Estimates multiple models, bootstraps them, forms studentized bootstrap
statistics, and computes Romano-Wolf stepdown adjusted p-values following the
main algorithm in Stata's \code{rwolf2} command.
}
\value{
An object of class \code{rwolf2}. Use \code{as.data.frame()} for the result
table.
}
\examples{
if (requireNamespace("haven", quietly = TRUE)) {
  auto <- haven::read_dta(system.file("extdata", "auto.dta", package = "rwolfy"))
  fit <- rwolf2(
    models = list(
      rw_iv(price ~ weight | length),
      rw_lm(price ~ weight + trunk)
    ),
    indepvars = list("weight", c("weight", "trunk")),
    data = auto,
    reps = 25,
    seed = 5
  )
  as.data.frame(fit)
}
}
