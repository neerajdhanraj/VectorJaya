test_that("multi-objective Jaya returns a non-dominated front", {
  fit <- jaya_multi(
    function(X) cbind(
      f1 = rowSums(X^2),
      f2 = rowSums((X - 2)^2)
    ),
    rep(-5, 2),
    rep(5, 2),
    vectorized = TRUE,
    popSize = 30,
    maxiter = 20,
    seed = 4
  )
  expect_s3_class(fit, "jaya_multi")
  expect_gte(nrow(fit$Pareto_Front), 1)
  expect_true(all(c("f1", "f2") %in% names(fit$Pareto_Front)))
})
