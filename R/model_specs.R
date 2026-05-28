rw_lm <- function(formula, robust = FALSE) {
  if (!inherits(formula, "formula")) {
    stop("`formula` must be a formula.", call. = FALSE)
  }
  structure(
    list(method = "lm", formula = formula, robust = isTRUE(robust)),
    class = "rw_model_spec"
  )
}

rw_iv <- function(formula, robust = FALSE) {
  if (!inherits(formula, "formula")) {
    stop("`formula` must be a formula.", call. = FALSE)
  }
  if (!is.call(formula[[3]]) || !identical(as.character(formula[[3]][[1]]), "|")) {
    stop("IV formulas must use `y ~ regressors | instruments`.", call. = FALSE)
  }
  structure(
    list(method = "iv", formula = formula, robust = isTRUE(robust)),
    class = "rw_model_spec"
  )
}
