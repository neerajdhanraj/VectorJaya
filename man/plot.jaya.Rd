\name{plot.jaya}
\alias{plot.jaya}
\alias{plot.cavjaya}
\title{Plot a Jaya Result}
\usage{
\method{plot}{jaya}(x, type = c("objective", "violation", "both"), ...)

\method{plot}{cavjaya}(x, ...)
}
\arguments{
\item{x}{A \code{"jaya"} object.}
\item{type}{Plot type.}
\item{...}{Additional graphical arguments.}
}
\value{The input object, invisibly.}
\description{Plots objective or violation history.}
