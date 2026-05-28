bootstrap_indices <- function(data, strata = NULL, cluster = NULL) {
  n <- NROW(data)
  if (!is.null(cluster)) {
    return(cluster_bootstrap_indices(data, strata = strata, cluster = cluster))
  }
  if (!is.null(strata)) {
    groups <- interaction(data[, strata, drop = FALSE], drop = TRUE, lex.order = TRUE)
    idx <- seq_len(n)
    return(unlist(
      lapply(split(idx, groups), function(i) sample(i, length(i), replace = TRUE)),
      use.names = FALSE
    ))
  }
  sample.int(n, n, replace = TRUE)
}

bootstrap_sample <- function(data, strata = NULL, cluster = NULL, idcluster = NULL) {
  if (is.null(cluster)) {
    if (!is.null(idcluster)) {
      stop("`idcluster` requires `cluster`.", call. = FALSE)
    }
    return(data[bootstrap_indices(data, strata = strata), , drop = FALSE])
  }

  if (is.null(idcluster)) {
    return(data[bootstrap_indices(data, strata = strata, cluster = cluster), , drop = FALSE])
  }

  cluster_id <- interaction(data[, cluster, drop = FALSE], drop = TRUE, lex.order = TRUE)
  out <- list()
  new_id <- 0L

  append_cluster_draws <- function(rows, sampled_clusters, clusters_s, strata_label = NULL) {
    pieces <- vector("list", length(sampled_clusters))
    for (i in seq_along(sampled_clusters)) {
      new_id <<- new_id + 1L
      idx <- rows[clusters_s == sampled_clusters[[i]]]
      piece <- data[idx, , drop = FALSE]
      piece[[idcluster]] <- new_id
      pieces[[i]] <- piece
    }
    pieces
  }

  if (is.null(strata)) {
    sampled <- sample(levels(cluster_id), nlevels(cluster_id), replace = TRUE)
    out <- append_cluster_draws(seq_len(NROW(data)), sampled, cluster_id)
  } else {
    strata_id <- interaction(data[, strata, drop = FALSE], drop = TRUE, lex.order = TRUE)
    for (s in levels(strata_id)) {
      rows <- which(strata_id == s)
      clusters_s <- droplevels(cluster_id[rows])
      sampled <- sample(levels(clusters_s), nlevels(clusters_s), replace = TRUE)
      out <- c(out, append_cluster_draws(rows, sampled, clusters_s))
    }
  }

  do.call(rbind, out)
}

cluster_bootstrap_indices <- function(data, strata = NULL, cluster) {
  cluster_id <- interaction(data[, cluster, drop = FALSE], drop = TRUE, lex.order = TRUE)
  if (is.null(strata)) {
    sampled_clusters <- sample(levels(cluster_id), nlevels(cluster_id), replace = TRUE)
    return(unlist(lapply(sampled_clusters, function(g) which(cluster_id == g)), use.names = FALSE))
  }

  strata_id <- interaction(data[, strata, drop = FALSE], drop = TRUE, lex.order = TRUE)
  out <- vector("list", nlevels(strata_id))
  names(out) <- levels(strata_id)
  for (s in levels(strata_id)) {
    rows <- which(strata_id == s)
    clusters_s <- droplevels(cluster_id[rows])
    sampled <- sample(levels(clusters_s), nlevels(clusters_s), replace = TRUE)
    out[[s]] <- unlist(lapply(sampled, function(g) rows[clusters_s == g]), use.names = FALSE)
  }
  unlist(out, use.names = FALSE)
}
