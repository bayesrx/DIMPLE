\name{plot_cohort_distances}
\alias{plot_cohort_distances}
\title{Plot cohort distances for a pair of cell types}
\usage{
plot_cohort_distances(exp, first_type, second_type, grouping_var = NULL)
}
\arguments{
\item{exp}{A MltplxExperiment with pairwise distances.}
\item{first_type}{First cell type in the distance pair.}
\item{second_type}{Second cell type in the distance pair.}
\item{grouping_var}{Optional metadata column for stratification.}
}
\value{A ggplot object.}
\description{Plot one mean distance per patient when patient identifiers are available, or one distance per slide otherwise.}
