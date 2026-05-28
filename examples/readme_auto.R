library(rwolfy)

auto <- haven::read_dta(system.file("extdata", "auto.dta", package = "rwolfy"))

auto_fit <- rwolf2(
  models = list(
    rw_iv(price ~ weight | length),
    rw_lm(price ~ weight + trunk)
  ),
  indepvars = list("weight", c("weight", "trunk")),
  data = auto,
  reps = 100,
  seed = 5
)

print(auto_fit)

stata_reference <- data.frame(
  model = c("price", "price", "price"),
  term = c("weight", "weight", "trunk"),
  model_p_value = c(0.0000, 0.0000, 0.5200),
  resample_p_value = c(0.0099, 0.0099, 0.5644),
  rw_p_value = c(0.0099, 0.0099, 0.5644)
)

auto_r <- transform(as.data.frame(auto_fit), hypothesis = seq_len(nrow(as.data.frame(auto_fit))))
auto_stata <- transform(stata_reference, hypothesis = seq_len(nrow(stata_reference)))
comparison <- merge(
  auto_r,
  auto_stata,
  by = c("hypothesis", "model", "term"),
  suffixes = c("_r", "_stata")
)
print(comparison)
