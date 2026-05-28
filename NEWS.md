# rwolfy 0.1.0

- Initial R implementation of Stata `rwolf2`'s Romano-Wolf stepdown bootstrap
  p-value algorithm.
- Supports `rw_lm()`, `rw_iv()`, and fitted `fixest::feols()` objects.
- Supports simple, stratified, and clustered bootstrap resampling.
- Supports Stata-style `idcluster` handling for clustered bootstrap resamples
  used with clustered `feols()` standard errors.
- Includes Stata README and PDF replication examples.
