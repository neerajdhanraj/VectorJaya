\name{jaya_asktell}
\alias{jaya_asktell}
\title{Ask-Tell Jaya Interface}
\usage{
jaya_asktell(
  lower,
  upper,
  n_var = length(lower),
  popSize = 30,
  maxiter = 100,
  opt = c("minimize", "maximize"),
  constraint_method = c("none", "feasibility", "penalty", "hybrid"),
  penalty = 10000,
  penalty_power = 2,
  hybrid_penalty = 1000,
  repair = c("reflect", "clip"),
  repair_fun = NULL,
  var_types = NULL,
  seed = NULL,
  early_stopping = FALSE,
  tolerance = 1e-08,
  patience = 20
)
}
\arguments{
\item{lower, upper}{Numeric bounds.}
\item{n_var}{Number of variables.}
\item{popSize}{Population size.}
\item{maxiter}{Maximum Jaya updates after initial evaluation.}
\item{opt}{Optimization direction.}
\item{constraint_method}{External constraint comparison method.}
\item{penalty}{Penalty coefficient.}
\item{penalty_power}{Positive penalty exponent.}
\item{hybrid_penalty}{Hybrid guidance coefficient.}
\item{repair}{Bound repair method.}
\item{repair_fun}{Optional problem-specific repair function.}
\item{var_types}{Variable types.}
\item{seed}{Optional random seed.}
\item{early_stopping}{Enable early stopping.}
\item{tolerance}{Minimum improvement threshold.}
\item{patience}{Number of non-improving updates allowed.}
}
\value{
A stateful object with \code{ask()}, \code{tell()}, \code{is_finished()},
\code{get_best()}, \code{get_best_feasible()}, and reporting methods.
}
\description{
Separates candidate generation from evaluation for external simulation and
experimental workflows.
}
\examples{
opt <- jaya_asktell(
  rep(-5, 2),
  rep(5, 2),
  popSize = 10,
  maxiter = 5,
  seed = 4
)
while (!opt$is_finished()) {
  X <- opt$ask()
  opt$tell(rowSums(X^2))
}
opt$get_best()
}
