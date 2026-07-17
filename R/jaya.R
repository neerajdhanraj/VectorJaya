#' Vectorized Jaya Optimization
#'
#' Minimizes or maximizes a scalar objective using the Jaya population update.
#' Candidate populations can be evaluated row by row or in one matrix call.
#' Inequality and equality constraints remain separate from the original
#' objective throughout the optimization.
#'
#' @param fun Objective function. With `vectorized = FALSE`, it receives one
#'   decision vector. With `vectorized = TRUE`, it receives a population matrix
#'   and returns one numeric value per row.
#' @param lower,upper Numeric lower and upper bounds.
#' @param n_var Number of decision variables. By default, `length(lower)`.
#' @param popSize Population size.
#' @param maxiter Maximum number of Jaya updates.
#' @param opt Optimization direction.
#' @param constraints `NULL`, a function, or a list of inequality constraints
#'   written as `g(x) <= 0`.
#' @param eq_constraints `NULL`, a function, or a list of equality constraints
#'   written as `h(x) = 0`.
#' @param constraint_method `NULL`, `"none"`, `"feasibility"`, `"penalty"`,
#'   or `"hybrid"`. When constraints are supplied, the default is
#'   `"feasibility"`; otherwise it is `"none"`.
#' @param vectorized Whether `fun` accepts a population matrix.
#' @param constraint_vectorized Whether constraint functions accept a
#'   population matrix.
#' @param repair Bound repair method, either `"reflect"` or `"clip"`.
#' @param repair_fun Optional problem-specific repair function with arguments
#'   `(X, lower, upper)`.
#' @param var_types Variable types: `"continuous"`, `"integer"`, or `"binary"`.
#' @param eq_tol Non-negative equality tolerance.
#' @param constraint_weights,eq_weights Optional positive constraint
#'   weights.
#' @param constraint_scale,eq_scale Optional positive scaling constants.
#' @param penalty Penalty coefficient for `constraint_method = "penalty"`.
#' @param penalty_power Positive penalty exponent.
#' @param hybrid_penalty Guidance coefficient for infeasible candidates under
#'   `constraint_method = "hybrid"`.
#' @param parallel Use a local parallel cluster for non-vectorized evaluations.
#' @param n_cores Number of workers used when `parallel = TRUE`.
#' @param seed Optional random seed.
#' @param early_stopping Stop after `patience` iterations without sufficient
#'   improvement.
#' @param tolerance Minimum change counted as improvement.
#' @param patience Number of consecutive non-improving iterations.
#' @param keep_population Retain the final population and evaluations.
#' @param trace Print brief progress messages.
#'
#' @return An object of class `"jaya"`. The `Best` component contains the
#'   selected decision vector, original objective value, violation, and
#'   feasibility. `Best_Feasible` stores the best feasible solution found.
#' @export
jaya <- function(
    fun,
    lower,
    upper,
    n_var = length(lower),
    popSize = 30,
    maxiter = 100,
    opt = c("minimize", "maximize"),
    constraints = NULL,
    eq_constraints = NULL,
    constraint_method = NULL,
    vectorized = FALSE,
    constraint_vectorized = FALSE,
    repair = c("reflect", "clip"),
    repair_fun = NULL,
    var_types = NULL,
    eq_tol = 1e-6,
    constraint_weights = NULL,
    eq_weights = NULL,
    constraint_scale = NULL,
    eq_scale = NULL,
    penalty = 1e4,
    penalty_power = 2,
    hybrid_penalty = 1e3,
    parallel = FALSE,
    n_cores = max(1L, parallel::detectCores(logical = TRUE) - 1L,
                  na.rm = TRUE),
    seed = NULL,
    early_stopping = FALSE,
    tolerance = 1e-8,
    patience = 20,
    keep_population = FALSE,
    trace = FALSE) {

  if (!is.function(fun)) {
    stop("`fun` must be a function.", call. = FALSE)
  }
  bounds <- .validate_bounds(lower, upper, n_var)
  lower <- bounds$lower
  upper <- bounds$upper
  n_var <- bounds$n_var
  popSize <- .validate_count(popSize, "popSize", minimum = 2L)
  maxiter <- .validate_count(maxiter, "maxiter", minimum = 1L)
  patience <- .validate_count(patience, "patience", minimum = 1L)
  opt <- match.arg(opt)
  repair <- match.arg(repair)
  var_types <- .validate_var_types(var_types, n_var)
  discrete_bounds <- .adjust_discrete_bounds(lower, upper, var_types)
  lower <- discrete_bounds$lower
  upper <- discrete_bounds$upper

  if (length(eq_tol) != 1L || !is.finite(eq_tol) || eq_tol < 0) {
    stop("`eq_tol` must be a non-negative number.", call. = FALSE)
  }
  if (length(penalty) != 1L || !is.finite(penalty) || penalty < 0 ||
      length(hybrid_penalty) != 1L || !is.finite(hybrid_penalty) ||
      hybrid_penalty < 0 ||
      length(penalty_power) != 1L || !is.finite(penalty_power) ||
      penalty_power <= 0) {
    stop("Penalty coefficients must be non-negative and `penalty_power` ",
         "must be positive.", call. = FALSE)
  }
  if (length(tolerance) != 1L || !is.finite(tolerance) || tolerance < 0) {
    stop("`tolerance` must be a non-negative number.", call. = FALSE)
  }

  has_constraints <-
    is.function(constraints) ||
    (is.list(constraints) && length(constraints) > 0L) ||
    is.function(eq_constraints) ||
    (is.list(eq_constraints) && length(eq_constraints) > 0L)
  if (is.null(constraint_method)) {
    constraint_method <- if (has_constraints) "feasibility" else "none"
  }
  constraint_method <- match.arg(
    constraint_method,
    c("none", "feasibility", "penalty", "hybrid")
  )
  if (has_constraints && constraint_method == "none") {
    warning("Constraints were supplied but `constraint_method = \"none\"`; ",
            "they will be evaluated and reported but will not guide selection.",
            call. = FALSE)
  }

  if (!is.null(seed)) {
    if (length(seed) != 1L || !is.finite(seed)) {
      stop("`seed` must be a finite scalar.", call. = FALSE)
    }
    set.seed(seed)
  }

  cluster <- .start_cluster(parallel, n_cores)
  if (!is.null(cluster)) {
    on.exit(parallel::stopCluster(cluster), add = TRUE)
  }

  evaluate_population <- function(X) {
    objective <- .evaluate_objective(X, fun, vectorized, opt, cluster)
    G <- .evaluate_constraint_set(
      X, constraints, constraint_vectorized, cluster, "inequality"
    )
    H <- .evaluate_constraint_set(
      X, eq_constraints, constraint_vectorized, cluster, "equality"
    )
    metrics <- .constraint_metrics(
      G, H, eq_tol,
      constraint_weights, eq_weights,
      constraint_scale, eq_scale,
      penalty_power
    )
    list(
      objective = objective,
      violation = metrics$violation,
      penalty_component = metrics$penalty_component,
      feasible = metrics$feasible
    )
  }

  pop <- .initialize_population(popSize, lower, upper)
  pop <- .repair_population(
    pop, lower, upper, repair, var_types, repair_fun
  )
  current <- evaluate_population(pop)

  best_feasible_x <- NULL
  best_feasible_obj <- if (opt == "minimize") Inf else -Inf

  update_archive <- function(X, objective, feasible) {
    idx <- which(feasible)
    if (!length(idx)) {
      return(invisible(NULL))
    }
    local <- if (opt == "minimize") {
      idx[which.min(objective[idx])]
    } else {
      idx[which.max(objective[idx])]
    }
    better <- is.null(best_feasible_x) ||
      (opt == "minimize" && objective[local] < best_feasible_obj) ||
      (opt == "maximize" && objective[local] > best_feasible_obj)
    if (better) {
      best_feasible_x <<- X[local, ]
      best_feasible_obj <<- objective[local]
    }
    invisible(NULL)
  }
  update_archive(pop, current$objective, current$feasible)

  history <- data.frame(
    iteration = integer(maxiter + 1L),
    best_objective = numeric(maxiter + 1L),
    best_violation = numeric(maxiter + 1L),
    feasible_count = integer(maxiter + 1L),
    mean_violation = numeric(maxiter + 1L)
  )

  record_history <- function(position, iteration) {
    order_now <- .rank_order(
      current$objective, current$violation, current$penalty_component,
      constraint_method, opt, penalty, hybrid_penalty
    )
    best_idx <- order_now[1L]
    history$iteration[position] <<- iteration
    history$best_objective[position] <<- current$objective[best_idx]
    history$best_violation[position] <<- current$violation[best_idx]
    history$feasible_count[position] <<- sum(current$feasible)
    history$mean_violation[position] <<- mean(current$violation)
    best_idx
  }

  best_idx <- record_history(1L, 0L)
  previous_measure <- .loss_values(
    current$objective[best_idx], opt
  ) + current$violation[best_idx]
  no_improvement <- 0L
  iterations_done <- 0L

  for (iter in seq_len(maxiter)) {
    order_now <- .rank_order(
      current$objective, current$violation, current$penalty_component,
      constraint_method, opt, penalty, hybrid_penalty
    )
    best_idx <- order_now[1L]
    worst_idx <- order_now[length(order_now)]
    best_x <- pop[best_idx, ]
    worst_x <- pop[worst_idx, ]

    R1 <- matrix(stats::runif(popSize * n_var),
                 nrow = popSize, ncol = n_var)
    R2 <- matrix(stats::runif(popSize * n_var),
                 nrow = popSize, ncol = n_var)
    B <- matrix(best_x, nrow = popSize, ncol = n_var, byrow = TRUE)
    W <- matrix(worst_x, nrow = popSize, ncol = n_var, byrow = TRUE)

    trial <- pop + R1 * (B - abs(pop)) - R2 * (W - abs(pop))
    trial <- .repair_population(
      trial, lower, upper, repair, var_types, repair_fun
    )
    proposed <- evaluate_population(trial)

    accept <- vapply(seq_len(popSize), function(i) {
      .prefer_trial(
        proposed$objective[i], proposed$violation[i],
        proposed$penalty_component[i],
        current$objective[i], current$violation[i],
        current$penalty_component[i],
        constraint_method, opt, penalty, hybrid_penalty
      )
    }, logical(1))

    if (any(accept)) {
      pop[accept, ] <- trial[accept, , drop = FALSE]
      current$objective[accept] <- proposed$objective[accept]
      current$violation[accept] <- proposed$violation[accept]
      current$penalty_component[accept] <-
        proposed$penalty_component[accept]
      current$feasible[accept] <- proposed$feasible[accept]
    }

    update_archive(pop, current$objective, current$feasible)
    iterations_done <- iter
    best_idx <- record_history(iter + 1L, iter)

    measure <- .loss_values(current$objective[best_idx], opt) +
      current$violation[best_idx]
    if (isTRUE(early_stopping)) {
      if (is.finite(previous_measure) &&
          abs(previous_measure - measure) <= tolerance) {
        no_improvement <- no_improvement + 1L
      } else {
        no_improvement <- 0L
      }
      previous_measure <- measure
      if (no_improvement >= patience) {
        if (isTRUE(trace)) {
          message("Early stopping at iteration ", iter, ".")
        }
        break
      }
    }

    if (isTRUE(trace) && (iter == 1L || iter %% 10L == 0L)) {
      message(
        sprintf(
          "Iteration %d: objective = %.8g, violation = %.4g, feasible = %d/%d",
          iter, current$objective[best_idx], current$violation[best_idx],
          sum(current$feasible), popSize
        )
      )
    }
  }

  history <- history[seq_len(iterations_done + 1L), , drop = FALSE]
  order_final <- .rank_order(
    current$objective, current$violation, current$penalty_component,
    constraint_method, opt, penalty, hybrid_penalty
  )
  selected <- order_final[1L]

  Best <- .make_best_frame(
    pop[selected, ], current$objective[selected],
    current$violation[selected], current$feasible[selected]
  )
  Best_Feasible <- if (is.null(best_feasible_x)) {
    NULL
  } else {
    .make_best_frame(best_feasible_x, best_feasible_obj, 0, TRUE)
  }

  feasible_history <- which(history$feasible_count > 0L)
  Stats <- list(
    final_feasible = isTRUE(Best[["feasible"]]),
    best_feasible_objective = if (is.null(Best_Feasible)) {
      NA_real_
    } else {
      Best_Feasible[["f(x)"]]
    },
    selected_objective = Best[["f(x)"]],
    selected_violation = Best[["violation"]],
    feasible_iterations = sum(history$feasible_count > 0L),
    first_feasible_iteration = if (!length(feasible_history)) {
      NA_integer_
    } else {
      history$iteration[feasible_history[1L]]
    }
  )

  result <- list(
    Best = Best,
    Best_Feasible = Best_Feasible,
    History = history,
    Convergence = history$best_objective,
    Stats = Stats,
    iterations = iterations_done,
    evaluations = popSize * (iterations_done + 1L),
    settings = list(
      opt = opt,
      popSize = popSize,
      maxiter = maxiter,
      vectorized = isTRUE(vectorized),
      constraint_vectorized = isTRUE(constraint_vectorized),
      constraint_method = constraint_method,
      repair = repair,
      eq_tol = eq_tol,
      penalty = penalty,
      penalty_power = penalty_power,
      hybrid_penalty = hybrid_penalty,
      parallel = isTRUE(parallel)
    ),
    call = match.call()
  )

  if (isTRUE(keep_population)) {
    result$Final_Population <- pop
    result$Final_Objective <- current$objective
    result$Final_Violation <- current$violation
  }

  class(result) <- "jaya"
  result
}

#' Feasibility-First Jaya
#'
#' Convenience wrapper around `jaya()` using feasibility-first constraint
#' handling.
#'
#' @inheritParams jaya
#' @param ... Additional arguments passed to `jaya()`.
#'
#' @return An object of class `"cavjaya"` and `"jaya"`.
#' @export
cavjaya <- function(
    fun, lower, upper, n_var = length(lower),
    constraints = NULL, eq_constraints = NULL,
    popSize = 30, maxiter = 100, seed = NULL,
    eq_tol = 1e-6, repair = "reflect", ...) {

  out <- jaya(
    fun = fun,
    lower = lower,
    upper = upper,
    n_var = n_var,
    popSize = popSize,
    maxiter = maxiter,
    constraints = constraints,
    eq_constraints = eq_constraints,
    constraint_method = "feasibility",
    repair = repair,
    eq_tol = eq_tol,
    seed = seed,
    ...
  )
  class(out) <- c("cavjaya", "jaya")
  out
}

#' Penalty-Based Jaya
#'
#' Convenience wrapper around `jaya()` using a static penalty.
#'
#' @inheritParams jaya
#' @param penalty_coef Non-negative penalty coefficient.
#' @param ... Additional arguments passed to `jaya()`.
#'
#' @return An object of class `"jaya"`.
#' @export
penalty_jaya <- function(
    fun, lower, upper, n_var = length(lower),
    constraints = NULL, eq_constraints = NULL,
    popSize = 30, maxiter = 100, seed = NULL,
    eq_tol = 1e-6, penalty_coef = 1e4,
    penalty_power = 2, repair = "reflect", ...) {

  jaya(
    fun = fun,
    lower = lower,
    upper = upper,
    n_var = n_var,
    popSize = popSize,
    maxiter = maxiter,
    constraints = constraints,
    eq_constraints = eq_constraints,
    constraint_method = "penalty",
    repair = repair,
    eq_tol = eq_tol,
    penalty = penalty_coef,
    penalty_power = penalty_power,
    seed = seed,
    ...
  )
}
