# rwolfy

`rwolfy` is an R implementation of Damian Clarke's Stata `rwolf2` command for
Romano-Wolf stepdown multiple-testing p-values.

## Installation

```r
# install.packages("remotes")
remotes::install_github("yixinsun1216/rwolfy")
```

The implementation follows the Stata ado's main algorithm:

1. Estimate each baseline model and collect the tested coefficients.
2. Bootstrap the full dataset, optionally within strata or by clusters.
3. Re-estimate all models on each bootstrap draw.
4. Form studentized bootstrap statistics `(b_boot - b_original) / se_boot`.
5. Apply the Romano-Wolf max-stat stepdown correction in the order of the
   observed test statistics.

## Basic Use

```r
library(rwolfy)

auto <- haven::read_dta(system.file("extdata", "auto.dta", package = "rwolfy"))

fit <- rwolf2(
  models = list(
    rw_iv(price ~ weight | length),
    rw_lm(price ~ weight + trunk)
  ),
  indepvars = list("weight", c("weight", "trunk")),
  data = auto,
  reps = 100,
  seed = 5
)

print(fit)
```

## fixest models

You can also pass fitted `fixest::feols()` objects. `rwolf2()` will refit the
same model on each bootstrap draw and will keep the model's `vcov`/`cluster`
standard-error settings:

```r
library(fixest)

m1 <- feols(price ~ weight | foreign, auto, vcov = ~foreign)
m2 <- feols(price ~ weight + trunk | foreign, auto, vcov = ~foreign)

fit <- rwolf2(
  models = list(m1, m2),
  indepvars = list("weight", c("weight", "trunk")),
  data = auto,
  reps = 100,
  cluster = "foreign",
  idcluster = ".rw_boot_cluster"
)
```

Here `cluster = "foreign"` controls bootstrap resampling. The `vcov = ~foreign`
inside `feols()` controls model-level clustered standard errors. `idcluster`
creates fresh bootstrap cluster IDs in each replicate, mirroring Stata's
`idcluster()` behavior when a sampled cluster appears more than once.

## What is supported

- `rw_lm()` for OLS.
- `rw_iv()` for two-stage least squares formulas of the form
  `y ~ regressors | instruments`.
- Fitted `fixest::feols()` models, including fixed effects and `fixest` vcov
  settings.
- Simple, stratified, and clustered bootstrap resampling.
- Stata-style `idcluster` handling for clustered bootstrap samples used with
  clustered `feols()` standard errors.
- Two-sided and one-sided tests, custom null values, Holm reference p-values,
  and bootstrap null-distribution plots.

The package does not parse arbitrary Stata-style model strings. For estimators
outside `rw_lm()`, `rw_iv()`, or `feols()`, add a model adapter before relying
on results.

The README comparison script is in `examples/readme_auto.R`. The PDF housing
example is in `examples/pdf_housing.R`. Slides comparing the R and Stata
reference outputs are in `slides/rwolf2_comparison.Rmd`.

## Notes

- `rwolf2()` accepts `rw_lm()`, `rw_iv()`, and fitted `fixest::feols()` models.
- `rw_iv()` accepts formulas in the usual IV form `y ~ regressors | instruments`.
- For IV models with exogenous controls, include those controls on both sides of
  the `|`, as in `rent ~ hsngval + pcturban | faminc + factor(region) + pcturban`.
- `robust = TRUE` uses an HC1 sandwich estimator for OLS and IV.
- For `feols()` models, standard errors come from the fitted object's `vcov`
  or `cluster` settings and are preserved in bootstrap refits.
- `onesided = "positive"` and `onesided = "negative"` follow Stata `rwolf2`
  naming: they describe the null direction, not R's usual greater/less
  alternative naming.
- Default p-values use the same plus-one finite-sample adjustment as Stata
  `rwolf2`; set `noplusone = TRUE` to disable it.
