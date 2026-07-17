#' @export
print.jaya <- function(x, ...) {
  cat("VectorJaya single-objective result\n")
  cat("  Objective:", format(x$Best[["f(x)"]], digits = 8), "\n")
  cat("  Violation:", format(x$Best[["violation"]], digits = 5), "\n")
  cat("  Feasible:", if (isTRUE(x$Best[["feasible"]])) "yes" else "no", "\n")
  cat("  Iterations:", x$iterations, "\n")
  invisible(x)
}

#' @export
summary.jaya <- function(object, ...) {
  out <- list(
    call = object$call,
    best = object$Best,
    best_feasible = object$Best_Feasible,
    iterations = object$iterations,
    evaluations = object$evaluations,
    settings = object$settings
  )
  class(out) <- "summary.jaya"
  out
}

#' @export
print.summary.jaya <- function(x, ...) {
  cat("VectorJaya optimization summary\n\n")
  print(x$best, row.names = FALSE)
  if (!is.null(x$best_feasible) &&
      !isTRUE(x$best[["feasible"]])) {
    cat("\nBest feasible solution found:\n")
    print(x$best_feasible, row.names = FALSE)
  }
  cat("\nIterations:", x$iterations,
      "\nEvaluations:", x$evaluations,
      "\nConstraint method:", x$settings$constraint_method, "\n")
  invisible(x)
}

#' Plot a Jaya Result
#'
#' @param x A `"jaya"` object.
#' @param type Plot type: `"objective"`, `"violation"`, or `"both"`.
#' @param ... Additional graphical arguments.
#'
#' @return The input object, invisibly.
#' @export
plot.jaya <- function(x, type = c("objective", "violation", "both"), ...) {
  type <- match.arg(type)
  h <- x$History

  if (type == "objective") {
    graphics::plot(
      h$iteration, h$best_objective, type = "l",
      xlab = "Iteration", ylab = "Best objective", ...
    )
  } else if (type == "violation") {
    graphics::plot(
      h$iteration, h$best_violation, type = "l",
      xlab = "Iteration", ylab = "Constraint violation", ...
    )
  } else {
    old <- graphics::par(mfrow = c(2L, 1L))
    on.exit(graphics::par(old), add = TRUE)
    graphics::plot(
      h$iteration, h$best_objective, type = "l",
      xlab = "Iteration", ylab = "Best objective", ...
    )
    graphics::plot(
      h$iteration, h$best_violation, type = "l",
      xlab = "Iteration", ylab = "Constraint violation", ...
    )
  }
  invisible(x)
}

#' @export
summary.cavjaya <- function(object, ...) {
  summary.jaya(object, ...)
}

#' @export
plot.cavjaya <- function(x, ...) {
  plot.jaya(x, ...)
}

#' @export
print.jaya_multi <- function(x, ...) {
  cat("VectorJaya multi-objective result\n")
  cat("  Objectives:", x$n_objectives, "\n")
  cat("  Non-dominated solutions:", nrow(x$Pareto_Front), "\n")
  cat("  Iterations:", x$iterations, "\n")
  invisible(x)
}

#' @export
summary.jaya_multi <- function(object, ...) {
  out <- list(
    call = object$call,
    n_objectives = object$n_objectives,
    front_size = nrow(object$Pareto_Front),
    objective_ranges = vapply(
      object$Pareto_Front[object$objective_names],
      range, numeric(2)
    ),
    iterations = object$iterations,
    evaluations = object$evaluations,
    settings = object$settings
  )
  class(out) <- "summary.jaya_multi"
  out
}

#' @export
print.summary.jaya_multi <- function(x, ...) {
  cat("VectorJaya multi-objective summary\n")
  cat("  Objectives:", x$n_objectives, "\n")
  cat("  Non-dominated solutions:", x$front_size, "\n")
  cat("  Iterations:", x$iterations, "\n")
  cat("  Evaluations:", x$evaluations, "\n\n")
  print(x$objective_ranges)
  invisible(x)
}

#' Plot a Multi-Objective Jaya Result
#'
#' @param x A `"jaya_multi"` object.
#' @param objectives Optional pair of objective names or indices.
#' @param ... Additional graphical arguments.
#'
#' @return The input object, invisibly.
#' @export
plot.jaya_multi <- function(x, objectives = NULL, ...) {
  plot_jaya_multi_pairwise(x, objectives = objectives, ...)
}

#' Plot a Pair of Pareto Objectives
#'
#' @param x A `"jaya_multi"` object.
#' @param objectives Optional pair of objective names or indices. The first two
#'   objectives are used by default.
#' @param ... Additional graphical arguments.
#'
#' @return The input object, invisibly.
#' @export
plot_jaya_multi_pairwise <- function(x, objectives = NULL, ...) {
  if (!inherits(x, "jaya_multi")) {
    stop("`x` must be a `jaya_multi` object.", call. = FALSE)
  }
  if (is.null(objectives)) {
    objectives <- x$objective_names[seq_len(min(2L, x$n_objectives))]
  }
  if (length(objectives) != 2L) {
    stop("Select exactly two objectives.", call. = FALSE)
  }
  if (is.numeric(objectives)) {
    if (any(objectives < 1L) || any(objectives > x$n_objectives)) {
      stop("Objective indices are out of range.", call. = FALSE)
    }
    objectives <- x$objective_names[as.integer(objectives)]
  }
  if (!all(objectives %in% x$objective_names)) {
    stop("Unknown objective name.", call. = FALSE)
  }

  graphics::plot(
    x$Pareto_Front[[objectives[1L]]],
    x$Pareto_Front[[objectives[2L]]],
    xlab = objectives[1L],
    ylab = objectives[2L],
    ...
  )
  invisible(x)
}

#' @export
print.jaya_asktell <- function(x, ...) {
  stats <- x$get_stats()
  cat("VectorJaya ask-tell optimizer\n")
  cat("  Phase:", stats$phase, "\n")
  cat("  Completed updates:", stats$iteration, "\n")
  cat("  Evaluations:", stats$evaluations, "\n")
  best <- x$get_best()
  if (!is.null(best)) {
    cat("  Best objective:", format(best[["f(x)"]], digits = 8), "\n")
  }
  invisible(x)
}
