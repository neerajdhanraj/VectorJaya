# Internal utilities -------------------------------------------------------

.validate_bounds <- function(lower, upper, n_var = NULL) {
  lower <- as.numeric(lower)
  upper <- as.numeric(upper)

  if (is.null(n_var)) {
    n_var <- length(lower)
  }
  if (length(n_var) != 1L || !is.finite(n_var) || n_var < 1 ||
      n_var != as.integer(n_var)) {
    stop("`n_var` must be a positive integer.", call. = FALSE)
  }
  n_var <- as.integer(n_var)

  if (length(lower) != n_var || length(upper) != n_var) {
    stop("`lower` and `upper` must have length `n_var`.", call. = FALSE)
  }
  if (any(!is.finite(lower)) || any(!is.finite(upper))) {
    stop("Bounds must be finite.", call. = FALSE)
  }
  if (any(lower > upper)) {
    stop("Each lower bound must be less than or equal to its upper bound.",
         call. = FALSE)
  }

  list(lower = lower, upper = upper, n_var = n_var)
}

.validate_count <- function(x, name, minimum = 1L) {
  if (length(x) != 1L || !is.finite(x) || x < minimum ||
      x != as.integer(x)) {
    stop(sprintf("`%s` must be an integer not smaller than %d.",
                 name, minimum), call. = FALSE)
  }
  as.integer(x)
}

.validate_var_types <- function(var_types, n_var) {
  if (is.null(var_types)) {
    return(rep("continuous", n_var))
  }
  var_types <- match.arg(
    as.character(var_types),
    choices = c("continuous", "integer", "binary"),
    several.ok = TRUE
  )
  if (length(var_types) == 1L) {
    var_types <- rep(var_types, n_var)
  }
  if (length(var_types) != n_var) {
    stop("`var_types` must have length one or `n_var`.", call. = FALSE)
  }
  var_types
}


.adjust_discrete_bounds <- function(lower, upper, var_types) {
  integer_cols <- which(var_types == "integer")
  if (length(integer_cols)) {
    lower[integer_cols] <- ceiling(lower[integer_cols])
    upper[integer_cols] <- floor(upper[integer_cols])
    if (any(lower[integer_cols] > upper[integer_cols])) {
      stop("An integer variable has no integer value within its bounds.",
           call. = FALSE)
    }
  }

  binary_cols <- which(var_types == "binary")
  if (length(binary_cols)) {
    lower[binary_cols] <- 0
    upper[binary_cols] <- 1
  }

  list(lower = lower, upper = upper)
}

.initialize_population <- function(pop_size, lower, upper) {
  n_var <- length(lower)
  U <- matrix(stats::runif(pop_size * n_var),
              nrow = pop_size, ncol = n_var)
  sweep(sweep(U, 2L, upper - lower, `*`), 2L, lower, `+`)
}

.repair_population <- function(X, lower, upper,
                               method = c("reflect", "clip"),
                               var_types = NULL,
                               repair_fun = NULL) {
  method <- match.arg(method)
  X <- as.matrix(X)
  expected_dim <- dim(X)
  n_var <- ncol(X)

  if (n_var != length(lower) || n_var != length(upper)) {
    stop("Population and bound dimensions do not match.", call. = FALSE)
  }

  if (method == "clip") {
    for (j in seq_len(n_var)) {
      X[, j] <- pmax(lower[j], pmin(upper[j], X[, j]))
    }
  } else {
    for (j in seq_len(n_var)) {
      span <- upper[j] - lower[j]
      if (span == 0) {
        X[, j] <- lower[j]
      } else {
        z <- (X[, j] - lower[j]) %% (2 * span)
        z[z > span] <- 2 * span - z[z > span]
        X[, j] <- lower[j] + z
      }
    }
  }

  if (!is.null(repair_fun)) {
    if (!is.function(repair_fun)) {
      stop("`repair_fun` must be a function.", call. = FALSE)
    }
    X <- as.matrix(repair_fun(X, lower, upper))
    if (!identical(dim(X), expected_dim)) {
      stop("`repair_fun` returned an object with invalid dimensions.",
           call. = FALSE)
    }
    if (any(!is.finite(X))) {
      stop("`repair_fun` returned non-finite values.", call. = FALSE)
    }
  }

  if (is.null(var_types)) {
    var_types <- rep("continuous", n_var)
  }

  integer_cols <- which(var_types == "integer")
  if (length(integer_cols)) {
    X[, integer_cols] <- round(X[, integer_cols, drop = FALSE])
  }

  binary_cols <- which(var_types == "binary")
  if (length(binary_cols)) {
    X[, binary_cols] <- ifelse(
      X[, binary_cols, drop = FALSE] >= 0.5, 1, 0
    )
  }

  for (j in seq_len(n_var)) {
    X[, j] <- pmax(lower[j], pmin(upper[j], X[, j]))
  }

  X
}

.evaluate_rows <- function(X, fun, cluster = NULL) {
  n <- nrow(X)
  evaluator <- function(i, candidates, objective) {
    value <- tryCatch(objective(candidates[i, ]),
                      error = function(e) NA_real_)
    if (length(value) != 1L || !is.numeric(value)) {
      return(NA_real_)
    }
    as.numeric(value)
  }

  if (is.null(cluster)) {
    values <- vapply(seq_len(n), evaluator, numeric(1),
                     candidates = X, objective = fun)
  } else {
    values <- unlist(
      parallel::parLapply(
        cluster, seq_len(n), evaluator, candidates = X, objective = fun
      ),
      use.names = FALSE
    )
  }
  values
}

.evaluate_objective <- function(X, fun, vectorized, opt, cluster = NULL) {
  n <- nrow(X)
  if (vectorized) {
    values <- tryCatch(
      fun(X),
      error = function(e) {
        stop("The vectorized objective failed: ", conditionMessage(e),
             call. = FALSE)
      }
    )
    if (is.matrix(values) && ncol(values) == 1L) {
      values <- values[, 1L]
    }
    if (!is.numeric(values) || length(values) != n) {
      stop("A vectorized single-objective function must return one numeric ",
           "value per population row.", call. = FALSE)
    }
    values <- as.numeric(values)
  } else {
    values <- .evaluate_rows(X, fun, cluster)
  }

  bad <- !is.finite(values)
  if (any(bad)) {
    values[bad] <- if (opt == "minimize") Inf else -Inf
  }
  values
}

.as_constraint_matrix <- function(value, n, label) {
  if (is.null(value)) {
    return(matrix(numeric(), nrow = n, ncol = 0L))
  }

  if (is.data.frame(value)) {
    value <- as.matrix(value)
  }

  if (is.vector(value) && !is.list(value)) {
    if (length(value) == n) {
      value <- matrix(as.numeric(value), nrow = n, ncol = 1L)
    } else if (n == 1L) {
      value <- matrix(as.numeric(value), nrow = 1L)
    } else {
      stop(sprintf("Vectorized %s constraints returned an invalid length.",
                   label), call. = FALSE)
    }
  } else {
    value <- as.matrix(value)
  }

  if (!is.numeric(value) || nrow(value) != n) {
    stop(sprintf("Vectorized %s constraints must return a numeric matrix ",
                 label),
         "with one row per candidate.", call. = FALSE)
  }

  value[!is.finite(value)] <- Inf
  value
}

.evaluate_constraint_set <- function(X, constraints,
                                     vectorized = FALSE,
                                     cluster = NULL,
                                     label = "inequality") {
  n <- nrow(X)

  if (is.null(constraints) ||
      (is.list(constraints) && length(constraints) == 0L)) {
    return(matrix(numeric(), nrow = n, ncol = 0L))
  }

  if (is.function(constraints)) {
    if (vectorized) {
      out <- tryCatch(
        constraints(X),
        error = function(e) {
          stop(sprintf("The vectorized %s constraint function failed: %s",
                       label, conditionMessage(e)), call. = FALSE)
        }
      )
      return(.as_constraint_matrix(out, n, label))
    }

    rows <- lapply(seq_len(n), function(i) {
      value <- tryCatch(
        constraints(X[i, ]),
        error = function(e) NA_real_
      )
      as.numeric(value)
    })
    widths <- lengths(rows)
    if (length(unique(widths)) != 1L) {
      stop(sprintf("The %s constraint function returned inconsistent lengths.",
                   label), call. = FALSE)
    }
    out <- matrix(unlist(rows, use.names = FALSE),
                  nrow = n, byrow = TRUE)
    out[!is.finite(out)] <- Inf
    return(out)
  }

  if (!is.list(constraints) ||
      !all(vapply(constraints, is.function, logical(1)))) {
    argument_name <- if (label == "equality") {
      "eq_constraints"
    } else {
      "constraints"
    }
    stop(sprintf("`%s` must be NULL, a function, or a list of functions.",
                 argument_name), call. = FALSE)
  }

  cols <- lapply(constraints, function(g) {
    if (vectorized) {
      value <- tryCatch(
        g(X),
        error = function(e) {
          stop(sprintf("A vectorized %s constraint failed: %s",
                       label, conditionMessage(e)), call. = FALSE)
        }
      )
      if (!is.numeric(value) || length(value) != n) {
        stop(sprintf("Each vectorized %s constraint must return one value ",
                     label),
             "per population row.", call. = FALSE)
      }
      as.numeric(value)
    } else {
      .evaluate_rows(X, g, cluster)
    }
  })

  out <- do.call(cbind, cols)
  out[!is.finite(out)] <- Inf
  out
}

.expand_parameter <- function(x, n, default, name, strictly_positive = FALSE) {
  if (n == 0L) {
    return(numeric())
  }
  if (is.null(x)) {
    x <- rep(default, n)
  } else if (length(x) == 1L) {
    x <- rep(as.numeric(x), n)
  } else {
    x <- as.numeric(x)
  }
  if (length(x) != n || any(!is.finite(x))) {
    stop(sprintf("`%s` must have length one or the number of constraints.",
                 name), call. = FALSE)
  }
  if (strictly_positive && any(x <= 0)) {
    stop(sprintf("`%s` must contain positive values.", name),
         call. = FALSE)
  }
  if (!strictly_positive && any(x < 0)) {
    stop(sprintf("`%s` must contain non-negative values.", name),
         call. = FALSE)
  }
  x
}

.constraint_metrics <- function(G, H, eq_tol,
                                constraint_weights = NULL,
                                eq_weights = NULL,
                                constraint_scale = NULL,
                                eq_scale = NULL,
                                penalty_power = 2) {
  n <- nrow(G)
  if (nrow(H) != n) {
    stop("Constraint matrices must have the same number of rows.",
         call. = FALSE)
  }

  wg <- .expand_parameter(
    constraint_weights, ncol(G), 1, "constraint_weights",
    strictly_positive = TRUE
  )
  wh <- .expand_parameter(
    eq_weights, ncol(H), 1, "eq_weights",
    strictly_positive = TRUE
  )
  sg <- .expand_parameter(
    constraint_scale, ncol(G), 1, "constraint_scale",
    strictly_positive = TRUE
  )
  sh <- .expand_parameter(
    eq_scale, ncol(H), 1, "eq_scale",
    strictly_positive = TRUE
  )

  if (ncol(G)) {
    Gex <- pmax(G, 0)
    Gex <- sweep(Gex, 2L, sg, `/`)
    g_linear <- as.numeric(Gex %*% wg)
    g_penalty <- as.numeric((Gex^penalty_power) %*% wg)
  } else {
    Gex <- G
    g_linear <- numeric(n)
    g_penalty <- numeric(n)
  }

  if (ncol(H)) {
    Hex <- pmax(abs(H) - eq_tol, 0)
    Hex <- sweep(Hex, 2L, sh, `/`)
    h_linear <- as.numeric(Hex %*% wh)
    h_penalty <- as.numeric((Hex^penalty_power) %*% wh)
  } else {
    Hex <- H
    h_linear <- numeric(n)
    h_penalty <- numeric(n)
  }

  violation <- g_linear + h_linear
  penalty_component <- g_penalty + h_penalty

  list(
    violation = violation,
    penalty_component = penalty_component,
    feasible = violation == 0,
    inequality_excess = Gex,
    equality_excess = Hex
  )
}

.loss_values <- function(objective, opt) {
  if (opt == "minimize") objective else -objective
}

.rank_order <- function(objective, violation, penalty_component,
                        method, opt, penalty, hybrid_penalty) {
  loss <- .loss_values(objective, opt)
  feasible <- violation == 0

  if (method == "none") {
    return(order(loss, na.last = TRUE))
  }

  if (method == "penalty") {
    score <- loss + penalty * penalty_component
    return(order(score, violation, loss, na.last = TRUE))
  }

  if (method == "feasibility") {
    primary <- ifelse(feasible, 0, 1)
    secondary <- ifelse(feasible, loss, violation)
    tertiary <- ifelse(feasible, violation, loss)
    return(order(primary, secondary, tertiary, na.last = TRUE))
  }

  primary <- ifelse(feasible, 0, 1)
  secondary <- ifelse(
    feasible, loss, loss + hybrid_penalty * penalty_component
  )
  order(primary, secondary, violation, loss, na.last = TRUE)
}

.prefer_trial <- function(obj_trial, viol_trial, pen_trial,
                          obj_parent, viol_parent, pen_parent,
                          method, opt, penalty, hybrid_penalty) {
  ord <- .rank_order(
    c(obj_trial, obj_parent),
    c(viol_trial, viol_parent),
    c(pen_trial, pen_parent),
    method, opt, penalty, hybrid_penalty
  )
  ord[1L] == 1L
}

.make_best_frame <- function(x, objective, violation, feasible) {
  out <- as.data.frame(matrix(as.numeric(x), nrow = 1L))
  names(out) <- paste0("x", seq_along(x))
  out[["f(x)"]] <- as.numeric(objective)
  out[["violation"]] <- as.numeric(violation)
  out[["feasible"]] <- as.logical(feasible)
  out
}

.start_cluster <- function(parallel, n_cores) {
  if (!isTRUE(parallel)) {
    return(NULL)
  }
  n_cores <- .validate_count(n_cores, "n_cores")
  parallel::makePSOCKcluster(n_cores)
}
