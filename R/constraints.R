#' Compute Constraint Violation
#'
#' Evaluates inequality constraints written as \eqn{g(x) <= 0} and equality
#' constraints written as \eqn{h(x) = 0}. Equality residuals within
#' `eq_tol` are treated as zero.
#'
#' @param x Numeric decision vector.
#' @param constraints `NULL`, a constraint function, or a list of inequality
#'   constraint functions.
#' @param eq_constraints `NULL`, a constraint function, or a list of equality
#'   constraint functions.
#' @param eq_tol Non-negative equality tolerance.
#' @param constraint_weights Optional positive inequality weights.
#' @param eq_weights Optional positive equality weights.
#' @param constraint_scale Optional positive inequality scaling constants.
#' @param eq_scale Optional positive equality scaling constants.
#' @param penalty_power Positive penalty exponent.
#'
#' @return A list containing total violation, the penalty component,
#'   feasibility, and individual residuals.
#' @export
compute_constraint_violation <- function(
    x,
    constraints = NULL,
    eq_constraints = NULL,
    eq_tol = 1e-6,
    constraint_weights = NULL,
    eq_weights = NULL,
    constraint_scale = NULL,
    eq_scale = NULL,
    penalty_power = 2) {

  x <- as.numeric(x)
  if (!length(x) || any(!is.finite(x))) {
    stop("`x` must be a finite numeric vector.", call. = FALSE)
  }
  if (length(eq_tol) != 1L || !is.finite(eq_tol) || eq_tol < 0) {
    stop("`eq_tol` must be a non-negative number.", call. = FALSE)
  }
  if (length(penalty_power) != 1L || !is.finite(penalty_power) ||
      penalty_power <= 0) {
    stop("`penalty_power` must be positive.", call. = FALSE)
  }

  X <- matrix(x, nrow = 1L)
  G <- .evaluate_constraint_set(X, constraints, FALSE, label = "inequality")
  H <- .evaluate_constraint_set(X, eq_constraints, FALSE, label = "equality")
  metrics <- .constraint_metrics(
    G, H, eq_tol,
    constraint_weights, eq_weights,
    constraint_scale, eq_scale,
    penalty_power
  )

  list(
    total_violation = metrics$violation[1L],
    penalty_component = metrics$penalty_component[1L],
    is_feasible = metrics$feasible[1L],
    n_violated = sum(metrics$inequality_excess[1L, , drop = TRUE] > 0) +
      sum(metrics$equality_excess[1L, , drop = TRUE] > 0),
    inequality = if (ncol(G)) G[1L, ] else numeric(),
    equality = if (ncol(H)) H[1L, ] else numeric()
  )
}

#' Compare Two Constrained Candidates
#'
#' @param obj1,obj2 Objective values.
#' @param viol1,viol2 Total constraint violations.
#' @param method Comparison method: `"feasibility"`, `"penalty"`,
#'   `"hybrid"`, or `"none"`.
#' @param opt Optimization direction.
#' @param penalty Penalty coefficient used by the penalty method.
#' @param hybrid_penalty Penalty coefficient used to guide infeasible
#'   candidates under the hybrid method.
#' @param penalty_power Positive penalty exponent.
#'
#' @return `TRUE` when the first candidate is preferred.
#' @export
is_better <- function(
    obj1, viol1, obj2, viol2,
    method = c("feasibility", "penalty", "hybrid", "none"),
    opt = c("minimize", "maximize"),
    penalty = 1e4,
    hybrid_penalty = 1e3,
    penalty_power = 1) {

  method <- match.arg(method)
  opt <- match.arg(opt)
  values <- c(obj1, viol1, obj2, viol2, penalty,
              hybrid_penalty, penalty_power)
  if (any(lengths(list(obj1, viol1, obj2, viol2)) != 1L) ||
      any(!is.finite(values))) {
    stop("Candidate values and coefficients must be finite scalars.",
         call. = FALSE)
  }
  if (viol1 < 0 || viol2 < 0 || penalty < 0 ||
      hybrid_penalty < 0 || penalty_power <= 0) {
    stop("Violations and penalty coefficients must be non-negative, and ",
         "`penalty_power` must be positive.", call. = FALSE)
  }

  .prefer_trial(
    obj1, viol1, viol1^penalty_power,
    obj2, viol2, viol2^penalty_power,
    method, opt, penalty, hybrid_penalty
  )
}
