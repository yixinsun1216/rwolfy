fit_rw_model <- function(spec, data, vcov_override = NULL) {
  if (inherits(spec, "rw_model_spec")) {
    return(switch(
      spec$method,
      lm = fit_rw_lm(spec, data),
      iv = fit_rw_iv(spec, data),
      stop("Unknown model method.", call. = FALSE)
    ))
  }
  if (inherits(spec, "fixest")) {
    return(fit_rw_fixest(spec, data, vcov_override = vcov_override))
  }

  stop(
    "Models must be `rw_lm()`, `rw_iv()`, or fitted `fixest::feols()` objects.",
    call. = FALSE
  )
}

fit_rw_lm <- function(spec, data) {
  mf <- stats::model.frame(spec$formula, data = data, na.action = stats::na.omit)
  y <- stats::model.response(mf)
  x <- stats::model.matrix(stats::terms(spec$formula), mf)
  fit <- stats::lm.fit(x, y)
  beta <- stats::coef(fit)
  residuals <- stats::residuals(fit)
  n <- NROW(x)
  k <- NCOL(x)
  xtx_inv <- safe_solve(crossprod(x))
  if (spec$robust) {
    meat <- crossprod(x, x * as.numeric(residuals^2))
    vcov <- (n / max(n - k, 1)) * xtx_inv %*% meat %*% xtx_inv
  } else {
    sigma2 <- sum(residuals^2) / max(n - k, 1)
    vcov <- sigma2 * xtx_inv
  }
  se <- sqrt(pmax(diag(vcov), 0))
  names(se) <- names(beta)
  list(
    method = "lm",
    depvar = as.character(spec$formula[[2]]),
    coef = beta,
    se = se,
    vcov = vcov,
    df = max(n - k, 1),
    n = n
  )
}

fit_rw_iv <- function(spec, data) {
  parts <- split_iv_formula(spec$formula)
  full_vars <- unique(c(all.vars(parts$x_formula), all.vars(parts$z_formula)))
  data <- data[stats::complete.cases(data[, full_vars, drop = FALSE]), , drop = FALSE]

  x_mf <- stats::model.frame(parts$x_formula, data = data, na.action = stats::na.pass)
  z_mf <- stats::model.frame(parts$z_formula, data = data, na.action = stats::na.pass)
  y <- stats::model.response(x_mf)
  x <- stats::model.matrix(parts$x_formula, x_mf)
  z <- stats::model.matrix(parts$z_formula, z_mf)

  if (NCOL(z) < NCOL(x)) {
    stop("The IV instrument matrix has fewer columns than the regressor matrix.", call. = FALSE)
  }

  zz_inv <- safe_solve(crossprod(z))
  xz <- crossprod(x, z)
  zy <- crossprod(z, y)
  bread_inv <- xz %*% zz_inv %*% t(xz)
  bread <- safe_solve(bread_inv)
  beta <- as.vector(bread %*% xz %*% zz_inv %*% zy)
  names(beta) <- colnames(x)
  residuals <- as.vector(y - x %*% beta)
  n <- NROW(x)
  k <- NCOL(x)

  if (spec$robust) {
    z_meat <- crossprod(z, z * as.numeric(residuals^2))
    meat <- xz %*% zz_inv %*% z_meat %*% zz_inv %*% t(xz)
    vcov <- (n / max(n - k, 1)) * bread %*% meat %*% bread
  } else {
    sigma2 <- sum(residuals^2) / max(n - k, 1)
    vcov <- sigma2 * bread
  }
  se <- sqrt(pmax(diag(vcov), 0))
  names(se) <- names(beta)
  list(
    method = "iv",
    depvar = as.character(spec$formula[[2]]),
    coef = beta,
    se = se,
    vcov = vcov,
    df = max(n - k, 1),
    n = n
  )
}

fit_rw_fixest <- function(spec, data, vcov_override = NULL) {
  if (!requireNamespace("fixest", quietly = TRUE)) {
    stop("The `fixest` package is required to use feols objects.", call. = FALSE)
  }

  if (!is.null(vcov_override) && !fixest_has_cluster_vcov(spec)) {
    vcov_override <- NULL
  }

  fit <- if (is.null(vcov_override)) {
    stats::update(spec, data = data)
  } else {
    stats::update(spec, data = data, vcov = vcov_override)
  }

  beta <- stats::coef(fit)
  se <- fixest::se(fit)
  vcov <- stats::vcov(fit)
  df <- attr(fit$cov.scaled, "df.t")
  if (is.null(df) || !is.finite(df)) {
    df <- max(stats::nobs(fit) - fit$nparams, 1)
  }

  list(
    method = "fixest",
    depvar = as.character(fit$fml_all$linear[[2]]),
    coef = beta,
    se = se[names(beta)],
    vcov = vcov,
    df = df,
    n = stats::nobs(fit),
    fit = fit
  )
}

fixest_has_cluster_vcov <- function(spec) {
  vc <- spec$summary_flags$vcov
  inherits(vc, "formula") && length(all.vars(vc)) > 0L
}

split_iv_formula <- function(formula) {
  rhs <- formula[[3]]
  y <- formula[[2]]
  x_rhs <- rhs[[2]]
  z_rhs <- rhs[[3]]
  env <- environment(formula)
  list(
    x_formula = stats::as.formula(
      paste(deparse1_compat(y), "~", deparse1_compat(x_rhs)),
      env = env
    ),
    z_formula = stats::as.formula(
      paste(deparse1_compat(y), "~", deparse1_compat(z_rhs)),
      env = env
    )
  )
}

safe_solve <- function(x) {
  out <- tryCatch(solve(x), error = function(e) NULL)
  if (!is.null(out)) {
    return(out)
  }
  sv <- svd(x)
  tol <- max(dim(x)) * max(sv$d) * .Machine$double.eps
  keep <- sv$d > tol
  if (!any(keep)) {
    stop("Design matrix has no estimable columns.", call. = FALSE)
  }
  sv$v[, keep, drop = FALSE] %*%
    (t(sv$u[, keep, drop = FALSE]) / sv$d[keep])
}

deparse1_compat <- function(expr) {
  paste(deparse(expr, width.cutoff = 500L), collapse = "")
}
