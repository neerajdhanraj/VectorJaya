\name{jaya}
\alias{jaya}
\title{Vectorized Jaya Optimization}
\usage{
jaya(
  fun,
  lower,
  upper,
  n_var = length(lower),
  popSize = 30,
  maxiter = 100,
  opt = c("minimize", "maximize"),
  constraints = NULL,
  eq_constraints = NULL,
  constraint_method = NULL,
  vectorized = FALSE,
  constraint_vectorized = FALSE,
  repair = c("reflect", "clip"),
  repair_fun = NULL,
  var_types = NULL,
  eq_tol = 1e-06,
  constraint_weights = NULL,
  eq_weights = NULL,
  constraint_scale = NULL,
  eq_scale = NULL,
  penalty = 10000,
  penalty_power = 2,
  hybrid_penalty = 1000,
  parallel = FALSE,
  n_cores = max(1L, parallel::detectCores(logical = TRUE) - 1L, na.rm = TRUE),
  seed = NULL,
  early_stopping = FALSE,
  tolerance = 1e-08,
  patience = 20,
  keep_population = FALSE,
  trace = FALSE
)
}
\arguments{
\item{fun}{Objective function. A vectorized function receives a population
matrix and returns one value per row.}
\item{lower, upper}{Numeric lower and upper bounds.}
\item{n_var}{Number of decision variables.}
\item{popSize}{Population size.}
\item{maxiter}{Maximum number of Jaya updates.}
\item{opt}{Optimization direction.}
\item{constraints}{Inequality constraints in the form \eqn{g(x) <= 0}.}
\item{eq_constraints}{Equality constraints in the form \eqn{h(x) = 0}.}
\item{constraint_method}{One of \code{"none"}, \code{"feasibility"},
\code{"penalty"}, or \code{"hybrid"}.}
\item{vectorized}{Whether \code{fun} accepts a population matrix.}
\item{constraint_vectorized}{Whether constraints accept a population matrix.}
\item{repair}{Bound repair method.}
\item{repair_fun}{Optional problem-specific repair function.}
\item{var_types}{Variable types: continuous, integer, or binary.}
\item{eq_tol}{Equality tolerance.}
\item{constraint_weights, eq_weights}{Optional positive constraint weights.}
\item{constraint_scale, eq_scale}{Optional positive scaling constants.}
\item{penalty}{Static penalty coefficient.}
\item{penalty_power}{Positive penalty exponent.}
\item{hybrid_penalty}{Hybrid guidance coefficient.}
\item{parallel}{Use a local cluster for row-wise evaluations.}
\item{n_cores}{Number of parallel workers.}
\item{seed}{Optional random seed.}
\item{early_stopping}{Enable early stopping.}
\item{tolerance}{Minimum improvement threshold.}
\item{patience}{Number of non-improving updates allowed.}
\item{keep_population}{Retain the final population.}
\item{trace}{Print progress messages.}
}
\value{
An object of class \code{"jaya"} containing the selected solution,
best feasible solution, convergence history, settings, and call.
}
\description{
Runs the Jaya population update with row-wise or matrix-based evaluation and
optional explicit constraint handling.
}
\examples{
sphere <- function(x) sum(x^2)
fit <- jaya(
  sphere,
  lower = rep(-5, 3),
  upper = rep(5, 3),
  popSize = 20,
  maxiter = 30,
  seed = 1
)
fit$Best

g1 <- function(x) 1 - x[1] - x[2]
fit_c <- jaya(
  function(x) sum(x^2),
  c(0, 0),
  c(2, 2),
  constraints = list(g1),
  constraint_method = "feasibility",
  popSize = 20,
  maxiter = 30,
  seed = 2
)
fit_c$Best
}
