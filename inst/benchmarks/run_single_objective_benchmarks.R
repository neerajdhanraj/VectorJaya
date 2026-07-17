# Example runtime comparison between row-wise and vectorized evaluation.
# Source benchmark_functions.R before running this script.

library(VectorJaya)

cases <- vectorjaya_benchmarks(dimension = 10)
results <- vector("list", length(cases))

for (i in seq_along(cases)) {
  problem <- cases[[i]]

  t_row <- system.time(
    row_fit <- jaya(
      problem$rowwise,
      problem$lower,
      problem$upper,
      popSize = 50,
      maxiter = 100,
      seed = 100 + i
    )
  )[["elapsed"]]

  t_vec <- system.time(
    vec_fit <- jaya(
      problem$vectorized,
      problem$lower,
      problem$upper,
      vectorized = TRUE,
      popSize = 50,
      maxiter = 100,
      seed = 100 + i
    )
  )[["elapsed"]]

  results[[i]] <- data.frame(
    function_name = problem$name,
    family = problem$family,
    rowwise_seconds = t_row,
    vectorized_seconds = t_vec,
    speedup = t_row / t_vec,
    rowwise_best = row_fit$Best[["f(x)"]],
    vectorized_best = vec_fit$Best[["f(x)"]]
  )
}

benchmark_results <- do.call(rbind, results)
print(benchmark_results)
