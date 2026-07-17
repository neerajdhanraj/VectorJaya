#' Ask-Tell Jaya Interface
#'
#' Creates a stateful optimizer for objective values evaluated by an external
#' simulator, experiment, service, or separate process. Call `$ask()` to obtain
#' candidates and `$tell()` to return their objective values.
#'
#' @param lower,upper Numeric lower and upper bounds.
#' @param n_var Number of decision variables.
#' @param popSize Population size.
#' @param maxiter Maximum number of Jaya updates after the initial evaluation.
#' @param opt Optimization direction.
#' @param constraint_method `"none"`, `"feasibility"`, `"penalty"`, or
#'   `"hybrid"`. External total violations can be supplied to `$tell()`.
#' @param penalty Penalty coefficient.
#' @param penalty_power Positive penalty exponent applied to supplied
#'   violations.
#' @param hybrid_penalty Hybrid guidance coefficient.
#' @param repair Bound repair method.
#' @param repair_fun Optional problem-specific repair function.
#' @param var_types Variable types.
#' @param seed Optional random seed.
#' @param early_stopping Enable stopping after insufficient improvement.
#' @param tolerance Minimum change counted as improvement.
#' @param patience Consecutive non-improving updates allowed.
#'
#' @return A list of functions and an internal state environment. The main
#'   methods are `ask()`, `tell()`, `is_finished()`, `get_best()`, and
#'   `get_best_feasible()`.
#' @export
jaya_asktell <- function(
    lower,
    upper,
    n_var = length(lower),
    popSize = 30,
    maxiter = 100,
    opt = c("minimize", "maximize"),
    constraint_method = c("none", "feasibility", "penalty", "hybrid"),
    penalty = 1e4,
    penalty_power = 2,
    hybrid_penalty = 1e3,
    repair = c("reflect", "clip"),
    repair_fun = NULL,
    var_types = NULL,
    seed = NULL,
    early_stopping = FALSE,
    tolerance = 1e-8,
    patience = 20) {

  bounds <- .validate_bounds(lower, upper, n_var)
  lower <- bounds$lower
  upper <- bounds$upper
  n_var <- bounds$n_var
  popSize <- .validate_count(popSize, "popSize", minimum = 2L)
  maxiter <- .validate_count(maxiter, "maxiter", minimum = 1L)
  patience <- .validate_count(patience, "patience", minimum = 1L)
  opt <- match.arg(opt)
  constraint_method <- match.arg(constraint_method)
  repair <- match.arg(repair)
  var_types <- .validate_var_types(var_types, n_var)
  discrete_bounds <- .adjust_discrete_bounds(lower, upper, var_types)
  lower <- discrete_bounds$lower
  upper <- discrete_bounds$upper

  if (penalty < 0 || hybrid_penalty < 0 || penalty_power <= 0 ||
      !is.finite(penalty) || !is.finite(hybrid_penalty) ||
      !is.finite(penalty_power)) {
    stop("Penalty coefficients must be non-negative and `penalty_power` ",
         "must be positive.", call. = FALSE)
  }
  if (tolerance < 0 || !is.finite(tolerance)) {
    stop("`tolerance` must be a non-negative number.", call. = FALSE)
  }
  if (!is.null(seed)) {
    if (length(seed) != 1L || !is.finite(seed)) {
      stop("`seed` must be a finite scalar.", call. = FALSE)
    }
    set.seed(seed)
  }

  state <- new.env(parent = emptyenv())
  state$phase <- "ready"
  state$iteration <- 0L
  state$population <- NULL
  state$objective <- NULL
  state$violation <- NULL
  state$penalty_component <- NULL
  state$pending <- NULL
  state$best <- NULL
  state$best_feasible <- NULL
  state$history <- data.frame(
    iteration = integer(),
    best_objective = numeric(),
    best_violation = numeric()
  )
  state$evaluations <- 0L
  state$no_improvement <- 0L
  state$previous_measure <- Inf

  update_best <- function() {
    ord <- .rank_order(
      state$objective, state$violation, state$penalty_component,
      constraint_method, opt, penalty, hybrid_penalty
    )
    idx <- ord[1L]
    state$best <- .make_best_frame(
      state$population[idx, ], state$objective[idx],
      state$violation[idx], state$violation[idx] == 0
    )

    feasible_idx <- which(state$violation == 0)
    if (length(feasible_idx)) {
      local <- if (opt == "minimize") {
        feasible_idx[which.min(state$objective[feasible_idx])]
      } else {
        feasible_idx[which.max(state$objective[feasible_idx])]
      }
      better_feasible <- is.null(state$best_feasible) ||
        (opt == "minimize" &&
           state$objective[local] < state$best_feasible[["f(x)"]]) ||
        (opt == "maximize" &&
           state$objective[local] > state$best_feasible[["f(x)"]])
      if (better_feasible) {
        state$best_feasible <- .make_best_frame(
          state$population[local, ], state$objective[local], 0, TRUE
        )
      }
    }

    measure <- .loss_values(state$objective[idx], opt) +
      state$violation[idx]
    state$history <- rbind(
      state$history,
      data.frame(
        iteration = state$iteration,
        best_objective = state$objective[idx],
        best_violation = state$violation[idx]
      )
    )
    measure
  }

  ask <- function() {
    if (state$phase == "finished") {
      return(NULL)
    }
    if (state$phase %in% c("awaiting_initial", "awaiting_update")) {
      stop("Call `$tell()` before requesting another population.",
           call. = FALSE)
    }

    if (state$phase == "ready") {
      state$population <- .initialize_population(
        popSize, lower, upper
      )
      state$population <- .repair_population(
        state$population, lower, upper, repair, var_types, repair_fun
      )
      state$pending <- state$population
      state$phase <- "awaiting_initial"
      return(state$pending)
    }

    if (state$iteration >= maxiter) {
      state$phase <- "finished"
      return(NULL)
    }

    ord <- .rank_order(
      state$objective, state$violation, state$penalty_component,
      constraint_method, opt, penalty, hybrid_penalty
    )
    best_x <- state$population[ord[1L], ]
    worst_x <- state$population[ord[length(ord)], ]

    R1 <- matrix(stats::runif(popSize * n_var),
                 nrow = popSize, ncol = n_var)
    R2 <- matrix(stats::runif(popSize * n_var),
                 nrow = popSize, ncol = n_var)
    B <- matrix(best_x, nrow = popSize, ncol = n_var, byrow = TRUE)
    W <- matrix(worst_x, nrow = popSize, ncol = n_var, byrow = TRUE)

    state$pending <- state$population +
      R1 * (B - abs(state$population)) -
      R2 * (W - abs(state$population))
    state$pending <- .repair_population(
      state$pending, lower, upper, repair, var_types, repair_fun
    )
    state$phase <- "awaiting_update"
    state$pending
  }

  tell <- function(values, violations = NULL, status = NULL) {
    if (!state$phase %in% c("awaiting_initial", "awaiting_update")) {
      stop("There is no pending population. Call `$ask()` first.",
           call. = FALSE)
    }

    n <- nrow(state$pending)
    values <- as.numeric(values)
    if (length(values) != n) {
      stop("`values` must contain one objective value per candidate.",
           call. = FALSE)
    }
    if (is.null(violations)) {
      violations <- numeric(n)
    }
    violations <- as.numeric(violations)
    if (length(violations) != n || any(!is.finite(violations)) ||
        any(violations < 0)) {
      stop("`violations` must contain one finite non-negative value per ",
           "candidate.", call. = FALSE)
    }
    if (is.null(status)) {
      status <- rep(TRUE, n)
    }
    if (is.character(status)) {
      status <- status %in% c("success", "ok", "complete")
    }
    status <- as.logical(status)
    if (length(status) != n || anyNA(status)) {
      stop("`status` must contain one logical or recognized status per ",
           "candidate.", call. = FALSE)
    }

    failed <- !status | !is.finite(values)
    values[failed] <- if (opt == "minimize") Inf else -Inf
    violations[failed] <- Inf
    penalty_component <- violations^penalty_power
    state$evaluations <- state$evaluations + n

    if (state$phase == "awaiting_initial") {
      state$objective <- values
      state$violation <- violations
      state$penalty_component <- penalty_component
      state$phase <- "running"
    } else {
      accept <- vapply(seq_len(n), function(i) {
        .prefer_trial(
          values[i], violations[i], penalty_component[i],
          state$objective[i], state$violation[i],
          state$penalty_component[i],
          constraint_method, opt, penalty, hybrid_penalty
        )
      }, logical(1))
      if (any(accept)) {
        state$population[accept, ] <-
          state$pending[accept, , drop = FALSE]
        state$objective[accept] <- values[accept]
        state$violation[accept] <- violations[accept]
        state$penalty_component[accept] <- penalty_component[accept]
      }
      state$iteration <- state$iteration + 1L
      state$phase <- "running"
    }

    measure <- update_best()
    if (isTRUE(early_stopping)) {
      if (is.finite(state$previous_measure) &&
          abs(state$previous_measure - measure) <= tolerance) {
        state$no_improvement <- state$no_improvement + 1L
      } else {
        state$no_improvement <- 0L
      }
      state$previous_measure <- measure
      if (state$no_improvement >= patience) {
        state$phase <- "finished"
      }
    }
    if (state$iteration >= maxiter) {
      state$phase <- "finished"
    }

    state$pending <- NULL
    invisible(NULL)
  }

  is_finished <- function() identical(state$phase, "finished")
  get_best <- function() state$best
  get_best_feasible <- function() state$best_feasible
  get_population <- function() {
    list(
      solutions = state$population,
      objective = state$objective,
      violation = state$violation
    )
  }
  get_history <- function() state$history
  get_stats <- function() {
    list(
      phase = state$phase,
      iteration = state$iteration,
      evaluations = state$evaluations
    )
  }

  out <- list(
    ask = ask,
    tell = tell,
    is_finished = is_finished,
    get_best = get_best,
    get_best_feasible = get_best_feasible,
    get_population = get_population,
    get_history = get_history,
    get_stats = get_stats,
    state = state
  )
  class(out) <- "jaya_asktell"
  out
}
