# Row-wise (non-vectorized) evaluation, serial and on a PSOCK cluster.

sphere <- function(x) sum(x^2)
two_objectives <- function(x) c(f1 = sum(x^2), f2 = sum((x - 2)^2))

run_single <- function(...) {
  jaya(
    sphere,
    rep(-5, 2),
    rep(5, 2),
    constraints = list(function(x) 1 - x[1] - x[2]),
    popSize = 10,
    maxiter = 5,
    seed = 6,
    ...
  )
}

run_multi <- function(...) {
  jaya_multi(
    two_objectives,
    rep(-5, 2),
    rep(5, 2),
    popSize = 10,
    maxiter = 5,
    seed = 7,
    ...
  )
}

test_that("row-wise multi-objective evaluation returns matching values", {
  fit <- run_multi()

  expect_s3_class(fit, "jaya_multi")
  front <- fit$Pareto_Front
  expect_gte(nrow(front), 1)
  x <- as.matrix(front[c("x1", "x2")])
  expect_equal(front$f1, rowSums(x^2), ignore_attr = TRUE)
})

test_that("parallel single-objective evaluation matches serial", {
  skip_on_cran()

  serial <- run_single()
  clustered <- run_single(parallel = TRUE, n_cores = 2)

  expect_equal(clustered$Best, serial$Best)
})

test_that("parallel multi-objective evaluation matches serial", {
  skip_on_cran()

  serial <- run_multi()
  clustered <- run_multi(parallel = TRUE, n_cores = 2)

  expect_equal(clustered$Pareto_Front, serial$Pareto_Front)
})
