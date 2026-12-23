#' Convert distances to a data frame
#'
#' @param x Object to process, typically a `MltplxExperiment` or `MltplxObject`.
#' @param ... Additional arguments passed to the class-specific method.
#' @seealso Methods for this generic provide class-specific arguments.
#' @export
dist_to_df <- function(x,...) UseMethod("dist_to_df")

#' Convert quantile distances to a data frame
#'
#' @param x Object to process, typically a `MltplxExperiment` or `MltplxObject`.
#' @param ... Additional arguments passed to the class-specific method.
#' @seealso Methods for this generic provide class-specific arguments.
#' @export
qdist_to_df <- function(x,...) UseMethod("qdist_to_df")

#' Update quantile distance matrices
#'
#' @param x Object to process, typically a `MltplxExperiment` or `MltplxObject`.
#' @param ... Additional arguments passed to the class-specific method.
#' @seealso Methods for this generic provide class-specific arguments.
#' @export
update_qdist <- function(x,...) UseMethod("update_qdist")

#' Count cells of each type
#'
#' @param x Object to process, typically a `MltplxExperiment` or `MltplxObject`.
#' @param ... Additional arguments passed to the class-specific method.
#' @seealso Methods for this generic provide class-specific arguments.
#' @export
cell_type_counts <- function(x,...) UseMethod("cell_type_counts")

#' Plot cell-type distance matrices
#'
#' @param x Object to process, typically a `MltplxExperiment` or `MltplxObject`.
#' @param ... Additional arguments passed to the class-specific method.
#' @seealso Methods for this generic provide class-specific arguments.
#' @export
plot_dist_matrix <- function(x,...) UseMethod("plot_dist_matrix")

#' Convert objects to a multiplex experiment
#'
#' @param x Object to process, typically a `MltplxExperiment` or `MltplxObject`.
#' @param ... Additional arguments passed to the class-specific method.
#' @seealso Methods for this generic provide class-specific arguments.
#' @export
as_MltplxExperiment <- function(x,...) UseMethod("as_MltplxExperiment")

#' Plot quantile distance matrices
#'
#' @param x Object to process, typically a `MltplxExperiment` or `MltplxObject`.
#' @param ... Additional arguments passed to the class-specific method.
#' @seealso Methods for this generic provide class-specific arguments.
#' @export
plot_qdist_matrix <- function(x,...) UseMethod("plot_qdist_matrix")

#' Plot cell-type intensity surfaces
#'
#' @param x Object to process, typically a `MltplxExperiment` or `MltplxObject`.
#' @param ... Additional arguments passed to the class-specific method.
#' @seealso Methods for this generic provide class-specific arguments.
#' @export
plot_intensity_surface <- function(x,...) UseMethod("plot_intensity_surface")
