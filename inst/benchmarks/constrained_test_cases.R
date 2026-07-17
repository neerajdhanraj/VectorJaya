# Constrained examples used with VectorJaya.

spring_design <- list(
  name = "Compression spring",
  lower = c(0.05, 0.25, 2),
  upper = c(2.0, 1.3, 15),
  objective = function(x) {
    d <- x[1]; D <- x[2]; N <- x[3]
    (N + 2) * D * d^2
  },
  constraints = list(
    function(x) {
      d <- x[1]; D <- x[2]; N <- x[3]
      1 - D^3 * N / (71785 * d^4)
    },
    function(x) {
      d <- x[1]; D <- x[2]
      (4 * D^2 - d * D) /
        (12566 * (D * d^3 - d^4)) +
        1 / (5108 * d^2) - 1
    },
    function(x) {
      d <- x[1]; D <- x[2]; N <- x[3]
      1 - 140.45 * d / (D^2 * N)
    },
    function(x) {
      d <- x[1]; D <- x[2]
      (d + D) / 1.5 - 1
    }
  ),
  eq_constraints = NULL
)

pressure_vessel <- list(
  name = "Pressure vessel",
  lower = c(0.0625, 0.0625, 10, 10),
  upper = c(6.1875, 6.1875, 200, 200),
  objective = function(x) {
    0.6224 * x[1] * x[3] * x[4] +
      1.7781 * x[2] * x[3]^2 +
      3.1661 * x[1]^2 * x[4] +
      19.84 * x[1]^2 * x[3]
  },
  constraints = list(
    function(x) -x[1] + 0.0193 * x[3],
    function(x) -x[2] + 0.00954 * x[3],
    function(x) -pi * x[3]^2 * x[4] -
      (4 / 3) * pi * x[3]^3 + 1296000,
    function(x) x[4] - 240
  ),
  eq_constraints = NULL
)

portfolio_covariance <- matrix(c(
  0.10, 0.02, 0.01, 0.00, 0.03,
  0.02, 0.08, 0.02, 0.01, 0.02,
  0.01, 0.02, 0.05, 0.01, 0.01,
  0.00, 0.01, 0.01, 0.03, 0.00,
  0.03, 0.02, 0.01, 0.00, 0.12
), nrow = 5, byrow = TRUE)

portfolio_return <- c(0.12, 0.10, 0.07, 0.03, 0.15)
target_return <- 0.10

portfolio <- list(
  name = "Portfolio allocation",
  lower = rep(0, 5),
  upper = rep(1, 5),
  objective = function(w) {
    as.numeric(t(w) %*% portfolio_covariance %*% w)
  },
  constraints = list(
    function(w) target_return - sum(w * portfolio_return)
  ),
  eq_constraints = list(
    function(w) sum(w) - 1
  )
)

portfolio_repair <- function(X, lower, upper) {
  X <- as.matrix(X)
  for (j in seq_len(ncol(X))) {
    X[, j] <- pmax(lower[j], pmin(upper[j], X[, j]))
  }
  totals <- rowSums(X)
  zero <- totals == 0
  if (any(zero)) {
    X[zero, ] <- 1 / ncol(X)
    totals[zero] <- 1
  }
  X / totals
}

run_case <- function(problem, method, seed,
                     popSize = 30, maxiter = 100,
                     repair_fun = NULL) {
  jaya(
    fun = problem$objective,
    lower = problem$lower,
    upper = problem$upper,
    constraints = problem$constraints,
    eq_constraints = problem$eq_constraints,
    constraint_method = method,
    repair_fun = repair_fun,
    popSize = popSize,
    maxiter = maxiter,
    seed = seed
  )
}
