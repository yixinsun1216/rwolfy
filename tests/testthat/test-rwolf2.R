test_that("rwolf2 computes deterministic OLS stepdown output", {
  set.seed(10)
  n <- 80
  dat <- data.frame(
    y1 = rnorm(n),
    y2 = rnorm(n),
    x = rnorm(n),
    z = rnorm(n)
  )
  dat$y1 <- dat$y1 + 0.5 * dat$x
  dat$y2 <- dat$y2 + 0.2 * dat$x + 0.1 * dat$z

  fit <- rwolf2(
    models = list(rw_lm(y1 ~ x + z), rw_lm(y2 ~ x + z)),
    indepvars = list("x", c("x", "z")),
    data = dat,
    reps = 25,
    seed = 99
  )

  expect_s3_class(fit, "rwolf2")
  expect_equal(nrow(as.data.frame(fit)), 3)
  expect_true(all(fit$results$rw_p_value >= fit$results$resample_p_value))
  expect_true(all(fit$results$rw_p_value >= 1 / 26))
})

test_that("rw_iv estimates a just-identified model", {
  set.seed(11)
  n <- 100
  z <- rnorm(n)
  u <- rnorm(n)
  x <- z + 0.4 * u + rnorm(n)
  y <- 1 + 2 * x + u
  dat <- data.frame(y = y, x = x, z = z)

  fit <- fit_rw_model(rw_iv(y ~ x | z), dat)

  expect_named(fit$coef)
  expect_true("x" %in% names(fit$coef))
  expect_lt(abs(unname(fit$coef["x"]) - 2), 0.5)
})

test_that("one-sided labels follow Stata semantics", {
  hypotheses <- list(
    list(estimate = -2, null = 0, std_error = 1, df = 100),
    list(estimate = 2, null = 0, std_error = 1, df = 100)
  )

  positive <- model_pvalues(hypotheses, "positive")
  negative <- model_pvalues(hypotheses, "negative")

  expect_lt(positive[[1]], 0.05)
  expect_gt(positive[[2]], 0.95)
  expect_gt(negative[[1]], 0.95)
  expect_lt(negative[[2]], 0.05)
})

test_that("rwolf2 accepts clustered fixest feols objects", {
  skip_if_not_installed("fixest")

  set.seed(12)
  n <- 90
  dat <- data.frame(
    y1 = rnorm(n),
    y2 = rnorm(n),
    x = rnorm(n),
    w = rnorm(n),
    id = rep(seq_len(15), each = 6),
    fe = rep(letters[1:3], length.out = n)
  )
  dat$y1 <- dat$y1 + 0.7 * dat$x + as.numeric(factor(dat$fe)) / 10
  dat$y2 <- dat$y2 + 0.4 * dat$x - 0.2 * dat$w + as.numeric(factor(dat$fe)) / 10

  m1 <- fixest::feols(y1 ~ x | fe, dat, vcov = ~id)
  m2 <- fixest::feols(y2 ~ x + w | fe, dat, vcov = ~id)

  fit <- rwolf2(
    models = list(m1, m2),
    indepvars = list("x", c("x", "w")),
    data = dat,
    reps = 20,
    seed = 23,
    cluster = "id",
    idcluster = ".rw_boot_id"
  )

  expect_s3_class(fit, "rwolf2")
  expect_equal(nrow(as.data.frame(fit)), 3)
  expect_true(all(is.finite(fit$results$rw_p_value)))
  expect_true(all(vapply(fit$baseline, `[[`, character(1), "method") == "fixest"))
})
