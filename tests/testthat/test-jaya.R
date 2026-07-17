test_that("single-objective Jaya returns a valid result", {
  fit <- jaya(
    function(x) sum(x^2),
    rep(-5, 3),
    rep(5, 3),
    popSize = 25,
    maxiter = 60,
    seed = 1
  )
  expect_s3_class(fit, "jaya")
  expect_true(is.finite(fit$Best[["f(x)"]]))
  expect_true(all(fit$Best[paste0("x", 1:3)] >= -5))
  expect_true(all(fit$Best[paste0("x", 1:3)] <= 5))
})

test_that("vectorized objective is accepted", {
  fit <- jaya(
    function(X) rowSums(X^2),
    rep(-5, 4),
    rep(5, 4),
    vectorized = TRUE,
    popSize = 20,
    maxiter = 20,
    seed = 2
  )
  expect_s3_class(fit, "jaya")
  expect_equal(fit$evaluations, 20 * 21)
})

test_that("feasibility-first method returns a feasible candidate", {
  fit <- jaya(
    function(x) sum(x^2),
    c(0, 0),
    c(2, 2),
    constraints = list(function(x) 1 - x[1] - x[2]),
    constraint_method = "feasibility",
    popSize = 35,
    maxiter = 80,
    seed = 3
  )
  expect_true(fit$Best[["feasible"]])
  expect_lte(fit$Best[["violation"]], 0)
})

test_that("constraint violation uses equality tolerance excess", {
  cv <- compute_constraint_violation(
    c(0.5, 0.5005),
    eq_constraints = list(function(x) sum(x) - 1),
    eq_tol = 0.001
  )
  expect_true(cv$is_feasible)
  expect_equal(cv$total_violation, 0)
})
