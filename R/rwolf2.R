rwolf2 <- function(models,
                   indepvars,
                   data,
                   reps = 100L,
                   seed = NULL,
                   nulls = NULL,
                   onesided = c("two-sided", "positive", "negative"),
                   strata = NULL,
                   cluster = NULL,
                   idcluster = NULL,
                   usevalid = FALSE,
                   noplusone = FALSE,
                   holm = FALSE,
                   keep_boot = TRUE,
                   verbose = FALSE) {
  onesided <- match.arg(onesided)
  if (!is.list(models) || length(models) == 0L) {
    stop(
      "`models` must be a non-empty list of `rw_lm()`, `rw_iv()`, or `fixest::feols()` models.",
      call. = FALSE
    )
  }
  if (!is.list(indepvars) || length(indepvars) != length(models)) {
    stop("`indepvars` must be a list with one character vector per model.", call. = FALSE)
  }
  reps <- as.integer(reps)
  if (!isTRUE(reps > 0L)) {
    stop("`reps` must be a positive integer.", call. = FALSE)
  }

  baseline <- lapply(models, fit_rw_model, data = data)
  hypotheses <- make_hypotheses(baseline, indepvars, nulls)
  observed_t <- observed_statistics(hypotheses, onesided)
  model_p <- model_pvalues(hypotheses, onesided)

  if (!is.null(seed)) {
    set.seed(seed)
  }

  boot_beta <- matrix(NA_real_, nrow = reps, ncol = length(hypotheses))
  boot_se <- matrix(NA_real_, nrow = reps, ncol = length(hypotheses))
  colnames(boot_beta) <- colnames(boot_se) <- hypothesis_labels(hypotheses)

  if (isTRUE(verbose)) {
    message("Bootstrap replications (", reps, "). This may take some time.")
  }

  for (b in seq_len(reps)) {
    boot_data <- bootstrap_sample(data, strata = strata, cluster = cluster, idcluster = idcluster)
    vcov_override <- if (is.null(idcluster)) NULL else stats::as.formula(paste("~", idcluster))
    boot_fits <- tryCatch(
      lapply(models, fit_rw_model, data = boot_data, vcov_override = vcov_override),
      error = function(e) e
    )
    if (inherits(boot_fits, "error")) {
      if (!isTRUE(usevalid)) {
        stop("Bootstrap replicate failed: ", conditionMessage(boot_fits), call. = FALSE)
      }
      next
    }
    boot_values <- extract_boot_values(boot_fits, hypotheses)
    boot_beta[b, ] <- boot_values$beta
    boot_se[b, ] <- boot_values$se
  }

  boot_t_signed <- sweep(boot_beta, 2L, vapply(hypotheses, `[[`, numeric(1), "estimate"), "-") /
    boot_se
  invalid <- !is.finite(boot_t_signed)
  if (any(invalid)) {
    if (isTRUE(usevalid)) {
      valid_rows <- rowSums(invalid) == 0L
      boot_t_signed <- boot_t_signed[valid_rows, , drop = FALSE]
      boot_beta <- boot_beta[valid_rows, , drop = FALSE]
      boot_se <- boot_se[valid_rows, , drop = FALSE]
    } else {
      warning(
        "Some bootstrap replicates produced invalid studentized statistics. ",
        "Use `usevalid = TRUE` to discard invalid rows.",
        call. = FALSE
      )
    }
  }

  step <- stepdown_pvalues(
    observed_t = observed_t,
    boot_t_signed = boot_t_signed,
    onesided = onesided,
    noplusone = noplusone
  )

  results <- data.frame(
    model = vapply(hypotheses, `[[`, character(1), "depvar"),
    term = vapply(hypotheses, `[[`, character(1), "term"),
    estimate = vapply(hypotheses, `[[`, numeric(1), "estimate"),
    std_error = vapply(hypotheses, `[[`, numeric(1), "std_error"),
    statistic = observed_t,
    model_p_value = model_p,
    resample_p_value = step$resample_p,
    rw_p_value = step$rw_p,
    stringsAsFactors = FALSE
  )
  if (isTRUE(holm)) {
    results$holm_p_value <- step$holm_p
  }

  out <- list(
    call = match.call(),
    models = models,
    baseline = baseline,
    hypotheses = hypotheses,
    results = results,
    reps = reps,
    valid_reps = NROW(boot_t_signed),
    onesided = onesided,
    nulls = vapply(hypotheses, `[[`, numeric(1), "null"),
    step_order = step$order,
    boot_t = if (isTRUE(keep_boot)) boot_t_signed else NULL,
    boot_beta = if (isTRUE(keep_boot)) boot_beta else NULL,
    boot_se = if (isTRUE(keep_boot)) boot_se else NULL
  )
  class(out) <- "rwolf2"
  out
}

make_hypotheses <- function(fits, indepvars, nulls) {
  terms <- unlist(indepvars, use.names = FALSE)
  if (is.null(nulls)) {
    nulls <- rep(0, length(terms))
  }
  if (length(nulls) != length(terms)) {
    stop("`nulls` must have one value per tested variable.", call. = FALSE)
  }

  out <- list()
  j <- 0L
  for (m in seq_along(fits)) {
    fit <- fits[[m]]
    for (term in indepvars[[m]]) {
      j <- j + 1L
      if (!term %in% names(fit$coef)) {
        stop(
          "Term `", term, "` was not found in model ", m, ". Available terms: ",
          paste(names(fit$coef), collapse = ", "),
          call. = FALSE
        )
      }
      out[[j]] <- list(
        model = m,
        depvar = fit$depvar,
        term = term,
        estimate = unname(fit$coef[[term]]),
        std_error = unname(fit$se[[term]]),
        df = fit$df,
        null = nulls[[j]]
      )
    }
  }
  out
}

observed_statistics <- function(hypotheses, onesided) {
  raw <- (vapply(hypotheses, `[[`, numeric(1), "estimate") -
    vapply(hypotheses, `[[`, numeric(1), "null")) /
    vapply(hypotheses, `[[`, numeric(1), "std_error")
  if (identical(onesided, "two-sided")) abs(raw) else raw
}

model_pvalues <- function(hypotheses, onesided) {
  tval <- (vapply(hypotheses, `[[`, numeric(1), "estimate") -
    vapply(hypotheses, `[[`, numeric(1), "null")) /
    vapply(hypotheses, `[[`, numeric(1), "std_error")
  df <- vapply(hypotheses, `[[`, numeric(1), "df")
  if (identical(onesided, "two-sided")) {
    return(2 * stats::pt(abs(tval), df = df, lower.tail = FALSE))
  }
  if (identical(onesided, "positive")) {
    return(stats::pt(tval, df = df, lower.tail = TRUE))
  }
  stats::pt(tval, df = df, lower.tail = FALSE)
}

extract_boot_values <- function(fits, hypotheses) {
  beta <- se <- rep(NA_real_, length(hypotheses))
  for (j in seq_along(hypotheses)) {
    h <- hypotheses[[j]]
    fit <- fits[[h$model]]
    if (h$term %in% names(fit$coef)) {
      beta[[j]] <- unname(fit$coef[[h$term]])
      se[[j]] <- unname(fit$se[[h$term]])
    }
  }
  list(beta = beta, se = se)
}

stepdown_pvalues <- function(observed_t, boot_t_signed, onesided, noplusone) {
  if (identical(onesided, "two-sided")) {
    boot_for_step <- abs(boot_t_signed)
    direction <- "upper"
  } else if (identical(onesided, "positive")) {
    boot_for_step <- boot_t_signed
    direction <- "lower"
  } else {
    boot_for_step <- boot_t_signed
    direction <- "upper"
  }

  candidates <- seq_along(observed_t)
  rw_p <- resample_p <- holm_p <- rep(NA_real_, length(observed_t))
  order <- integer()
  previous_rw <- NA_real_
  reps <- NROW(boot_for_step)
  holm_factor <- length(observed_t)

  while (length(candidates) > 0L) {
    if (identical(direction, "lower")) {
      selected <- candidates[which.min(observed_t[candidates])]
      empirical <- do.call(pmin, as.data.frame(boot_for_step[, candidates, drop = FALSE]))
      rw_raw <- p_count(sum(empirical <= observed_t[[selected]], na.rm = TRUE), reps, noplusone)
      res_raw <- p_count(
        sum(boot_for_step[, selected] <= observed_t[[selected]], na.rm = TRUE),
        reps,
        noplusone
      )
    } else {
      selected <- candidates[which.max(observed_t[candidates])]
      empirical <- do.call(pmax, as.data.frame(boot_for_step[, candidates, drop = FALSE]))
      rw_raw <- p_count(sum(empirical >= observed_t[[selected]], na.rm = TRUE), reps, noplusone)
      res_raw <- p_count(
        sum(boot_for_step[, selected] >= observed_t[[selected]], na.rm = TRUE),
        reps,
        noplusone
      )
    }

    rw_p[[selected]] <- if (is.na(previous_rw)) rw_raw else max(rw_raw, previous_rw)
    resample_p[[selected]] <- res_raw
    holm_p[[selected]] <- min(res_raw * holm_factor, 1)
    previous_rw <- rw_p[[selected]]
    order <- c(order, selected)
    candidates <- setdiff(candidates, selected)
    holm_factor <- holm_factor - 1L
  }

  list(rw_p = rw_p, resample_p = resample_p, holm_p = holm_p, order = order)
}

p_count <- function(count, reps, noplusone) {
  if (isTRUE(noplusone)) {
    return(count / reps)
  }
  (count + 1) / (reps + 1)
}

hypothesis_labels <- function(hypotheses) {
  paste(
    vapply(hypotheses, `[[`, character(1), "depvar"),
    vapply(hypotheses, `[[`, character(1), "term"),
    sep = ":"
  )
}
