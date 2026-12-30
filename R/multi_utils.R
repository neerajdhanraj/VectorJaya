# Multi-objective utilities -----------------------------------------------

.dominates <- function(a, b) {
  all(a <= b) && any(a < b)
}

.nondominated_sort <- function(F) {
  F <- as.matrix(F)
  n <- nrow(F)
  dominated <- vector("list", n)
  count <- integer(n)
  rank <- integer(n)

  first <- integer()
  for (p in seq_len(n)) {
    for (q in seq_len(n)) {
      if (p == q) {
        next
      }
      if (.dominates(F[p, ], F[q, ])) {
        dominated[[p]] <- c(dominated[[p]], q)
      } else if (.dominates(F[q, ], F[p, ])) {
        count[p] <- count[p] + 1L
      }
    }
    if (count[p] == 0L) {
      rank[p] <- 1L
      first <- c(first, p)
    }
  }

  fronts <- list(first)
  level <- 1L
  while (length(fronts[[level]])) {
    next_front <- integer()
    for (p in fronts[[level]]) {
      for (q in dominated[[p]]) {
        count[q] <- count[q] - 1L
        if (count[q] == 0L) {
          rank[q] <- level + 1L
          next_front <- c(next_front, q)
        }
      }
    }
    level <- level + 1L
    fronts[[level]] <- unique(next_front)
  }

  if (!length(fronts[[length(fronts)]])) {
    fronts <- fronts[-length(fronts)]
  }
  list(rank = rank, fronts = fronts)
}

.crowding_distance <- function(F, fronts) {
  F <- as.matrix(F)
  distance <- numeric(nrow(F))

  for (front in fronts) {
    m <- length(front)
    if (m == 0L) {
      next
    }
    if (m <= 2L) {
      distance[front] <- Inf
      next
    }
    for (j in seq_len(ncol(F))) {
      ord <- front[order(F[front, j])]
      distance[ord[c(1L, m)]] <- Inf
      range_j <- F[ord[m], j] - F[ord[1L], j]
      if (!is.finite(range_j) || range_j == 0) {
        next
      }
      for (k in 2L:(m - 1L)) {
        if (is.finite(distance[ord[k]])) {
          distance[ord[k]] <- distance[ord[k]] +
            (F[ord[k + 1L], j] - F[ord[k - 1L], j]) / range_j
        }
      }
    }
  }
  distance
}

.normalized_sum <- function(F) {
  F <- as.matrix(F)
  out <- matrix(0, nrow(F), ncol(F))
  for (j in seq_len(ncol(F))) {
    lo <- min(F[, j])
    hi <- max(F[, j])
    if (is.finite(hi - lo) && hi > lo) {
      out[, j] <- (F[, j] - lo) / (hi - lo)
    }
  }
  rowSums(out)
}

.multi_order <- function(F) {
  sorted <- .nondominated_sort(F)
  crowd <- .crowding_distance(F, sorted$fronts)
  aggregate <- .normalized_sum(F)
  order(sorted$rank, -crowd, aggregate)
}

.evaluate_multi_objective <- function(X, fun, vectorized, cluster = NULL) {
  n <- nrow(X)

  if (vectorized) {
    values <- tryCatch(
      fun(X),
      error = function(e) {
        stop("The vectorized multi-objective function failed: ",
             conditionMessage(e), call. = FALSE)
      }
    )
    values <- as.matrix(values)
    if (!is.numeric(values) || nrow(values) != n || ncol(values) < 2L) {
      stop("A vectorized multi-objective function must return a numeric ",
           "matrix with one row per candidate and at least two columns.",
           call. = FALSE)
    }
  } else {
    evaluator <- function(i, candidates, objective) {
      value <- tryCatch(objective(candidates[i, ]),
                        error = function(e) NA_real_)
      as.numeric(value)
    }
    if (is.null(cluster)) {
      rows <- lapply(seq_len(n), evaluator, candidates = X, objective = fun)
    } else {
      rows <- parallel::parLapply(
        cluster, seq_len(n), evaluator, candidates = X, objective = fun
      )
    }
    widths <- lengths(rows)
    if (length(unique(widths)) != 1L || widths[1L] < 2L) {
      stop("A multi-objective function must return the same number of ",
           "objectives for every candidate, with at least two objectives.",
           call. = FALSE)
    }
    values <- matrix(unlist(rows, use.names = FALSE),
                     nrow = n, byrow = TRUE)
  }

  values[!is.finite(values)] <- Inf
  values
}

.prune_archive <- function(X, F, archive_size) {
  combined <- cbind(X, F)
  keep_unique <- !duplicated(signif(combined, 14))
  X <- X[keep_unique, , drop = FALSE]
  F <- F[keep_unique, , drop = FALSE]

  sort_result <- .nondominated_sort(F)
  front <- sort_result$fronts[[1L]]
  X <- X[front, , drop = FALSE]
  F <- F[front, , drop = FALSE]

  if (nrow(X) > archive_size) {
    crowd <- .crowding_distance(F, list(seq_len(nrow(F))))
    aggregate <- .normalized_sum(F)
    keep <- order(-crowd, aggregate)[seq_len(archive_size)]
    X <- X[keep, , drop = FALSE]
    F <- F[keep, , drop = FALSE]
  }

  list(X = X, F = F)
}
