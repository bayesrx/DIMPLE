#' Plots quantile distance matrices for selected slides in a `MltplxExperiment` object
#' @param mltplx_experiment `MltplxExperiment` objects
#' @param slide_ids Vector of ids of slides whose distance matrices you'd like
#' to print
#' @param mode String indicating plot type, either "heatmap" or "network"
#' @param net_threshold When mode is "network", edges below this absolute value are
#' excluded from the plot
#' @param ... Additional arguments to the single-slide plotting method.
#' @return list of ggplot2 objects
#' @importFrom magrittr `%>%`
#' @import ggplot2
#' @export
plot_qdist_matrix.MltplxExperiment <- function(mltplx_experiment, slide_ids,
                                               mode = "heatmap",
                                               net_threshold = 0, ...) {

  filtered_exp = filter_MltplxExp(mltplx_experiment, slide_ids)
  lapply(filtered_exp, function(slide) {
    plot_qdist_matrix(slide, mode = mode,
                            net_threshold = net_threshold, ...)
  })
}
