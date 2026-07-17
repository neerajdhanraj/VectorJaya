\name{is_better}
\alias{is_better}
\title{Compare Two Constrained Candidates}
\usage{
is_better(
  obj1,
  viol1,
  obj2,
  viol2,
  method = c("feasibility", "penalty", "hybrid", "none"),
  opt = c("minimize", "maximize"),
  penalty = 10000,
  hybrid_penalty = 1000,
  penalty_power = 1
)
}
\arguments{
\item{obj1, obj2}{Objective values.}
\item{viol1, viol2}{Total constraint violations.}
\item{method}{Comparison method.}
\item{opt}{Optimization direction.}
\item{penalty}{Penalty coefficient.}
\item{hybrid_penalty}{Hybrid guidance coefficient.}
\item{penalty_power}{Positive penalty exponent.}
}
\value{\code{TRUE} when the first candidate is preferred.}
\description{
Compares two candidates using unconstrained, feasibility-first, penalty, or
hybrid rules.
}
