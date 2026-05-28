library(rwolfy)

hsng <- haven::read_dta(system.file("extdata", "hsng.dta", package = "rwolfy"))
hsng$region <- factor(hsng$region)

housing_fit <- rwolf2(
  models = list(
    rw_iv(rent ~ hsngval + pcturban | faminc + region + pcturban),
    rw_iv(popden ~ hsngval + pcturban | faminc + region + pcturban),
    rw_iv(popgrow ~ hsngval + pcturban | faminc + region + pcturban),
    rw_iv(hsng ~ hsngval + pcturban | faminc + region + pcturban)
  ),
  indepvars = list("hsngval", "hsngval", "hsngval", "hsngval"),
  data = hsng,
  reps = 10000,
  seed = 2
)

print(housing_fit)

stata_reference <- data.frame(
  model = c("rent", "popden", "popgrow", "hsng"),
  term = rep("hsngval", 4),
  model_p_value = c(0.0000, 0.0654, 0.0019, 0.0236),
  resample_p_value = c(0.0169, 0.0845, 0.0107, 0.0106),
  rw_p_value = c(0.0169, 0.0845, 0.0169, 0.0460)
)

housing_r <- transform(as.data.frame(housing_fit), hypothesis = seq_len(nrow(as.data.frame(housing_fit))))
housing_stata <- transform(stata_reference, hypothesis = seq_len(nrow(stata_reference)))
comparison <- merge(
  housing_r,
  housing_stata,
  by = c("hypothesis", "model", "term"),
  suffixes = c("_r", "_stata")
)
print(comparison)
