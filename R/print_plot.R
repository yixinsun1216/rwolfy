print.rwolf2 <- function(x, digits = 4, ...) {
  cat("\nRomano-Wolf step-down adjusted p-values\n")
  if (x$valid_reps == x$reps) {
    cat("Number of resamples:", x$reps, "\n\n")
  } else {
    cat("Number of valid resamples:", x$valid_reps, "of", x$reps, "\n\n")
  }

  out <- x$results
  out$model_p_value <- format_p(out$model_p_value, digits)
  out$resample_p_value <- format_p(out$resample_p_value, digits)
  out$rw_p_value <- format_p(out$rw_p_value, digits)
  if ("holm_p_value" %in% names(out)) {
    out$holm_p_value <- format_p(out$holm_p_value, digits)
  }
  names(out) <- sub("_", " ", names(out), fixed = TRUE)
  print(out, row.names = FALSE, right = FALSE)
  invisible(x)
}

as.data.frame.rwolf2 <- function(x, row.names = NULL, optional = FALSE, ...) {
  x$results
}

plot.rwolf2 <- function(x, terms = seq_len(NCOL(x$boot_t)), breaks = "Sturges", ...) {
  if (is.null(x$boot_t)) {
    stop("This object was created with `keep_boot = FALSE`; no bootstrap draws are available.", call. = FALSE)
  }
  old_par <- graphics::par(no.readonly = TRUE)
  on.exit(graphics::par(old_par), add = TRUE)
  nr <- ceiling(sqrt(length(terms)))
  nc <- ceiling(length(terms) / nr)
  graphics::par(mfrow = c(nr, nc))
  for (j in terms) {
    h <- x$hypotheses[[j]]
    vals <- if (identical(x$onesided, "two-sided")) abs(x$boot_t[, j]) else x$boot_t[, j]
    graphics::hist(
      vals,
      breaks = breaks,
      main = paste0(h$depvar, " - ", h$term),
      xlab = "Studentized bootstrap statistic",
      col = "grey85",
      border = "white",
      ...
    )
    graphics::abline(v = x$results$statistic[[j]], col = "red", lwd = 2)
  }
  invisible(x)
}

format_p <- function(x, digits) {
  formatC(x, format = "f", digits = digits)
}
