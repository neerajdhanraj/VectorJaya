\name{cavjaya}
\alias{cavjaya}
\title{Feasibility-First Jaya}
\usage{
cavjaya(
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
\item{repair}{Bound repair method.}
\item{...}{Additional arguments passed to \code{\link{jaya}}.}
}
\value{An object of classes \code{"cavjaya"} and \code{"jaya"}.}
\description{
A convenience wrapper around \code{\link{jaya}} using feasibility-first
constraint handling.
}
