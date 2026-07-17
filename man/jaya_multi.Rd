\name{jaya_multi}
\alias{jaya_multi}
\title{Multi-Objective Vectorized Jaya Optimization}
\usage{
jaya_multi(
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
  n_cores = max(1L, parallel::detectCores(logical = TRUE) - 1L, na.rm = TRUE),
  seed = NULL,
  keep_population = FALSE,
  trace = FALSE
)
}
\arguments{
\item{fun}{Multi-objective function returning a numeric vector or matrix.}
\item{lower, upper}{Numeric bounds.}
\item{n_var}{Number of variables.}
\item{popSize}{Population size.}
\item{maxiter}{Maximum updates.}
\item{opt}{Optimization direction for each objective.}
\item{vectorized}{Whether \code{fun} accepts a population matrix.}
\item{repair}{Bound repair method.}
\item{repair_fun}{Optional problem-specific repair function.}
\item{var_types}{Variable types.}
\item{archive_size}{Maximum non-dominated archive size.}
\item{parallel}{Use a local cluster for row-wise evaluations.}
\item{n_cores}{Number of parallel workers.}
\item{seed}{Optional random seed.}
\item{keep_population}{Retain the final population.}
\item{trace}{Print progress messages.}
}
\value{
An object of class \code{"jaya_multi"} containing the Pareto front and
optimization history.
}
\description{
Runs a multi-objective Jaya search with non-dominated sorting, crowding
distance, and archive management.
}
\examples{
objectives <- function(X) {
  cbind(
    f1 = rowSums(X^2),
    f2 = rowSums((X - 2)^2)
  )
}
fit <- jaya_multi(
  objectives,
  rep(-5, 2),
  rep(5, 2),
  vectorized = TRUE,
  popSize = 25,
  maxiter = 20,
  seed = 3
)
head(fit$Pareto_Front)
}
