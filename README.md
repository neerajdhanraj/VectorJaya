# VectorJaya

`VectorJaya` implements the Jaya optimization algorithm with matrix-based
population evaluation and explicit constraint handling. The package keeps the
main interface small:

- `jaya()` for single-objective problems
- `jaya_multi()` for multi-objective problems
- `jaya_asktell()` when objective values are produced outside R

Lower-level wrappers, `cavjaya()` and `penalty_jaya()`, are included for direct
constraint-method comparisons.

## Installation

```r
# After cloning the repository:
install.packages(".", repos = NULL, type = "source")
```

For development use:

```r
# install.packages("pak")
pak::pak("neerajbokde/VectorJaya")
```

## Single-objective optimization

```r
library(VectorJaya)

sphere <- function(x) sum(x^2)

fit <- jaya(
  fun = sphere,
  lower = rep(-5, 5),
  upper = rep(5, 5),
  popSize = 40,
  maxiter = 150,
  seed = 11
)

fit$Best
plot(fit)
```

A vectorized objective receives the complete population matrix and returns one
value per row:

```r
sphere_matrix <- function(X) rowSums(X^2)

fit_vec <- jaya(
  fun = sphere_matrix,
  lower = rep(-5, 10),
  upper = rep(5, 10),
  vectorized = TRUE,
  popSize = 50,
  maxiter = 100,
  seed = 11
)
```

## Constrained optimization

Inequalities use the form `g(x) <= 0`; equalities use `h(x) = 0`.

```r
objective <- function(x) sum(x^2)
g1 <- function(x) 1 - x[1] - x[2]

fit_constrained <- jaya(
  fun = objective,
  lower = c(0, 0),
  upper = c(2, 2),
  constraints = list(g1),
  constraint_method = "feasibility",
  repair = "reflect",
  popSize = 40,
  maxiter = 150,
  seed = 23
)

fit_constrained$Best
```

Available constraint methods are `"feasibility"`, `"penalty"`, and `"hybrid"`.
Original objective values and constraint violations are stored separately in
all returned objects.

## Multi-objective optimization

```r
two_objectives <- function(X) {
  cbind(
    f1 = rowSums(X^2),
    f2 = rowSums((X - 2)^2)
  )
}

front <- jaya_multi(
  fun = two_objectives,
  lower = rep(-5, 3),
  upper = rep(5, 3),
  vectorized = TRUE,
  popSize = 80,
  maxiter = 120,
  seed = 31
)

head(front$Pareto_Front)
plot(front)
```

## Ask-tell optimization

```r
opt <- jaya_asktell(
  lower = rep(-5, 3),
  upper = rep(5, 3),
  popSize = 30,
  maxiter = 50,
  seed = 7
)

while (!opt$is_finished()) {
  candidates <- opt$ask()
  values <- rowSums(candidates^2)
  opt$tell(values)
}

opt$get_best()
```

The scripts under `inst/benchmarks` define the benchmark functions and
constrained examples used with the package.

## License

VectorJaya is available under the MIT License.
