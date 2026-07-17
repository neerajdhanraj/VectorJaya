\name{penalty_jaya}
\alias{penalty_jaya}
\title{Penalty-Based Jaya}
\usage{
penalty_jaya(
  fun,
  lower,
  upper,
  n_var = length(lower),
  constraints = NULL,
  eq_constraints = NULL,
  popSize = 30,
  maxiter = 100,
  seed = NULL,
  eq_tol = 1e-06,
  penalty_coef = 10000,
  penalty_power = 2,
  repair = "reflect",
  ...
)
}
\arguments{
\item{fun}{Objective function.}
\item{lower, upper}{Numeric bounds.}
\item{n_var}{Number of variables.}
\item{constraints}{Inequality constraints.}
\item{eq_constraints}{Equality constraints.}
\item{popSize}{Population size.}
\item{maxiter}{Maximum updates.}
\item{seed}{Optional random seed.}
\item{eq_tol}{Equality tolerance.}
\item{penalty_coef}{Non-negative penalty coefficient.}
\item{penalty_power}{Positive penalty exponent.}
\item{repair}{Bound repair method.}
\item{...}{Additional arguments passed to \code{\link{jaya}}.}
}
\value{An object of class \code{"jaya"}.}
\description{
A convenience wrapper around \code{\link{jaya}} using a static penalty.
}
