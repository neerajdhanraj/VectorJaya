library(VectorJaya)

sphere <- function(x) sum(x^2)
fit <- jaya(sphere, rep(-5, 4), rep(5, 4), seed = 1)
print(fit)

constraint <- function(x) 1 - x[1] - x[2]
constrained <- jaya(
  function(x) sum(x^2),
  c(0, 0),
  c(2, 2),
  constraints = list(constraint),
  constraint_method = "feasibility",
  seed = 2
)
print(constrained)
