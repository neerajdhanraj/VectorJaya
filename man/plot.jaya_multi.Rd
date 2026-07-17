\name{plot.jaya_multi}
\alias{plot.jaya_multi}
\alias{plot_jaya_multi_pairwise}
\title{Plot Multi-Objective Results}
\usage{
\method{plot}{jaya_multi}(x, objectives = NULL, ...)

plot_jaya_multi_pairwise(x, objectives = NULL, ...)
}
\arguments{
\item{x}{A \code{"jaya_multi"} object.}
\item{objectives}{Two objective names or indices.}
\item{...}{Additional graphical arguments.}
}
\value{The input object, invisibly.}
\description{Plots a selected pair of Pareto objectives.}
