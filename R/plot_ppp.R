#' Plots the point processes associated with selected slides of  a
#' `MltplxExperiment` object.
#' @param mltplx_experiment `MltplxExperiment` object
#' @param slide_ids Vector of slide ids whose point processes you would like
#' to plot.
#' @return list of ggplot2 objects
#' @import ggplot2
#' @importFrom magrittr `%>%`
#' @export
plot_ppp <- function(mltplx_experiment,slide_ids) {
  objs <- filter_mltplx_objects(mltplx_experiment,slide_ids)
  if (!length(objs)) stop("ids not present in given `MltplxExperiment` object")
  ids <- vapply(objs, function(obj) as.character(obj$slide_id), character(1))
  types <- sort(unique(unlist(lapply(objs, function(obj) obj$mltplx_image$cell_types))))
  lapply(slide_ids[slide_ids %in% ids], function(id) {
    slide_plot(objs[[match(id, ids)]]$mltplx_image, id = id, types = types)
  })
}
