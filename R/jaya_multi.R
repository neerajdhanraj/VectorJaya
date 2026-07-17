#' Multi-Objective Vectorized Jaya Optimization
#'
#' Uses the Jaya population update with non-dominated sorting, crowding
#' distance, and an external archive of non-dominated solutions.
#'
#' @param fun Multi-objective function. A row-wise function returns a numeric
#'   vector. A vectorized function returns a matrix with one row per candidate.
#' @param lower,upper Numeric lower and upper bounds.
#' @param n_var Number of decision variables.
#' @param popSize Population size.
#' @param maxiter Maximum number of Jaya updates.
#' @param opt `"minimize"` or `"maximize"` for each objective. A single value
#'   is recycled after the number of objectives is known.
#' @param vectorized Whether `fun` accepts a population matrix.
#' @param repair Bound repair method.
#' @param repair_fun Optional problem-specific repair function.
#' @param var_types Variable types.
#' @param archive_size Maximum number of non-dominated solutions retained.
#' @param parallel Use a local parallel cluster for row-wise evaluations.
#' @param n_cores Number of parallel workers.
#' @param seed Optional random seed.
#' @param keep_population Retain the final population and objective matrix.
#' @param trace Print brief progress messages.
#'
#' @return An object of class `"jaya_multi"` containing `Pareto_Front`,
#'   `History`, and settings.
#' @export
jaya_multi <- function(
    fun,
    lower,
    upper,
    n_var = length(lower),
    popSize = 60,
    maxiter = 100,
    opt = "minimize",
    vectorized = FALSE,
    repair = c("reflect", "clip"),
    repair_fun = NULL,
    var_types = NULL,
    archive_size = 250,
    parallel = FALSE,
    n_cores = max(1L, parallel::detectCores(logical = TRUE) - 1L,
                  na.rm = TRUE),
    seed = NULL,
    keep_population = FALSE,
    trace = FALSE) {

  if (!is.function(fun)) {
    stop("`fun` must be a function.", call. = FALSE)
  }
  bounds <- .validate_bounds(lower, upper, n_var)
  lower <- bounds$lower
  upper <- bounds$upper
  n_var <- bounds$n_var
  popSize <- .validate_count(popSize, "popSize", minimum = 3L)
  maxiter <- .validate_count(maxiter, "maxiter", minimum = 1L)
  archive_size <- .validate_count(
    archive_size, "archive_size", minimum = 2L
  )
  repair <- match.arg(repair)
  var_types <- .validate_var_types(var_types, n_var)
  discrete_bounds <- .adjust_discrete_bounds(lower, upper, var_types)
  lower <- discrete_bounds$lower
  upper <- discrete_bounds$upper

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

  pop <- .initialize_population(popSize, lower, upper)
  pop <- .repair_population(
    pop, lower, upper, repair, var_types, repair_fun
  )
  F_original <- .evaluate_multi_objective(pop, fun, vectorized, cluster)
  n_obj <- ncol(F_original)

  opt <- match.arg(
    as.character(opt),
    choices = c("minimize", "maximize"),
    several.ok = TRUE
  )
  if (length(opt) == 1L) {
    opt <- rep(opt, n_obj)
  }
  if (length(opt) != n_obj) {
    stop("`opt` must have length one or the number of objectives.",
         call. = FALSE)
  }
  signs <- ifelse(opt == "minimize", 1, -1)
  F_loss <- sweep(F_original, 2L, signs, `*`)

  archive <- .prune_archive(pop, F_loss, archive_size)
  archive_original <- sweep(archive$F, 2L, signs, `*`)

  history <- data.frame(
    iteration = 0:maxiter,
    front_size = integer(maxiter + 1L),
    population_front_size = integer(maxiter + 1L)
  )
  history$front_size[1L] <- nrow(archive$X)
  history$population_front_size[1L] <-
    length(.nondominated_sort(F_loss)$fronts[[1L]])

  iterations_done <- 0L

  for (iter in seq_len(maxiter)) {
    order_now <- .multi_order(F_loss)
    first_front <- .nondominated_sort(F_loss)$fronts[[1L]]
    aggregate <- .normalized_sum(F_loss[first_front, , drop = FALSE])
    best_idx <- first_front[which.min(aggregate)]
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
    trial_original <- .evaluate_multi_objective(
      trial, fun, vectorized, cluster
    )
    trial_loss <- sweep(trial_original, 2L, signs, `*`)

    combined_x <- rbind(pop, trial)
    combined_original <- rbind(F_original, trial_original)
    combined_loss <- rbind(F_loss, trial_loss)
    select_order <- .multi_order(combined_loss)
    keep <- select_order[seq_len(popSize)]

    pop <- combined_x[keep, , drop = FALSE]
    F_original <- combined_original[keep, , drop = FALSE]
    F_loss <- combined_loss[keep, , drop = FALSE]

    archive_candidates_x <- rbind(archive$X, pop)
    archive_candidates_loss <- rbind(archive$F, F_loss)
    archive <- .prune_archive(
      archive_candidates_x, archive_candidates_loss, archive_size
    )
    # Convert the retained minimization form back without re-evaluating.
    archive_original <- sweep(archive$F, 2L, signs, `*`)

    iterations_done <- iter
    history$front_size[iter + 1L] <- nrow(archive$X)
    history$population_front_size[iter + 1L] <-
      length(.nondominated_sort(F_loss)$fronts[[1L]])

    if (isTRUE(trace) && (iter == 1L || iter %% 10L == 0L)) {
      message(
        sprintf(
          "Iteration %d: archive = %d, population front = %d",
          iter, history$front_size[iter + 1L],
          history$population_front_size[iter + 1L]
        )
      )
    }
  }

  objective_names <- colnames(F_original)
  if (is.null(objective_names) ||
      any(!nzchar(objective_names))) {
    objective_names <- paste0("f", seq_len(n_obj))
  }
  decision_names <- paste0("x", seq_len(n_var))
  Pareto_Front <- data.frame(
    archive$X, archive_original, check.names = FALSE
  )
  names(Pareto_Front) <- c(decision_names, objective_names)

  result <- list(
    Pareto_Front = Pareto_Front,
    History = history[seq_len(iterations_done + 1L), , drop = FALSE],
    iterations = iterations_done,
    evaluations = popSize * (iterations_done + 1L),
    n_var = n_var,
    n_objectives = n_obj,
    objective_names = objective_names,
    settings = list(
      opt = opt,
      popSize = popSize,
      maxiter = maxiter,
      vectorized = isTRUE(vectorized),
      repair = repair,
      archive_size = archive_size,
      parallel = isTRUE(parallel)
    ),
    call = match.call()
  )

  if (isTRUE(keep_population)) {
    result$Final_Population <- pop
    result$Final_Objectives <- F_original
  }

  class(result) <- "jaya_multi"
  result
}
