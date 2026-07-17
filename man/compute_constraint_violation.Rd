\name{compute_constraint_violation}
\alias{compute_constraint_violation}
\title{Compute Constraint Violation}
\usage{
compute_constraint_violation(
  x,
  constraints = NULL,
  eq_constraints = NULL,
  eq_tol = 1e-06,
  constraint_weights = NULL,
  eq_weights = NULL,
  constraint_scale = NULL,
  eq_scale = NULL,
  penalty_power = 2
)
}
\arguments{
\item{x}{Numeric decision vector.}
\item{constraints}{Inequality constraints.}
\item{eq_constraints}{Equality constraints.}
\item{eq_tol}{Equality tolerance.}
\item{constraint_weights, eq_weights}{Optional positive weights.}
\item{constraint_scale, eq_scale}{Optional positive scales.}
\item{penalty_power}{Positive penalty exponent.}
}
\value{
A list containing total violation, penalty component, feasibility, and
individual residuals.
}
\description{
Computes excess inequality and equality residuals while keeping them separate
from the original objective.
}
