library(VectorJaya)

quadratic_tradeoff <- function(X) {
  cbind(
    f1 = rowSums(X^2),
    f2 = rowSums((X - 2)^2)
  )
}

four_objectives <- function(X) {
  cbind(
    f1 = rowSums(X^2),
    f2 = rowSums(abs(X)),
    f3 = rowSums(X^3),
    f4 = rowSums(X^4)
  )
}

small_case <- jaya_multi(
  quadratic_tradeoff,
  lower = rep(-5, 3),
  upper = rep(5, 3),
  vectorized = TRUE,
  popSize = 60,
  maxiter = 100,
  seed = 21
)

medium_case <- jaya_multi(
  four_objectives,
  lower = rep(-2, 8),
  upper = rep(2, 8),
  vectorized = TRUE,
  popSize = 100,
  maxiter = 150,
  seed = 22
)
