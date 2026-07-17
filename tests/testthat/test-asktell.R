test_that("ask-tell workflow completes", {
  opt <- jaya_asktell(
    rep(-5, 2),
    rep(5, 2),
    popSize = 12,
    maxiter = 5,
    seed = 5
  )

  while (!opt$is_finished()) {
    X <- opt$ask()
    opt$tell(rowSums(X^2))
  }

  best <- opt$get_best()
  expect_true(is.data.frame(best))
  expect_true(is.finite(best[["f(x)"]]))
  expect_equal(opt$get_stats()$iteration, 5)
})
