#' Plots quantile of intensities for selected mask cell type and ppp for selected slides of
#' `MltplxExperiment` object.
#' @param mltplx_experiment `MltplxExperiment` object
#' @param mask_type Name of cell type you want to plot quantiles of intensities
#' @param q_probs Data frame with columns "from" and "to" with quantile ranges
#' as percentage points, i.e. 25 for first quartile, 50 for median, etc. Note
#' that these ranges *can* overlap.
#' @param slide_ids Vector of slide ids for which you would like to plot
#' @return list of ggplot plots, one for each slide in `slide_ids`
#' @importFrom magrittr `%>%`
#' @import RColorBrewer
#' @importFrom fuzzyjoin fuzzy_join
#' @import ggplot2
#' @export
plot_quantile_intensity_surface <- function(mltplx_experiment,mask_type,q_probs,slide_ids) {
  objs <- filter_mltplx_objects(mltplx_experiment,slide_ids)

  ids <- vapply(objs, function(obj) as.character(obj$slide_id), character(1))
  objs <- objs[match(slide_ids[slide_ids %in% ids], ids)]
  if (!length(objs)) stop("No selected slides are present in this experiment.")
  df <- purrr::map_df(seq_along(objs),\(i) {
    obj <- objs[[i]]
    if(is.list(obj$quantile_dist) && !is.null(obj$quantile_dist$mask_type) &&
      obj$quantile_dist$mask_type == mask_type &&
      all(obj$quantile_dist$quantiles$p1 == q_probs$from) &&
      all(obj$quantile_dist$quantiles$p2 == q_probs$to)
       ){
      joined_q<- obj$quantile_dist$xy_qfac
      joined_q$slide_id<-obj$slide_id
      joined_q%>%left_join(obj$quantile_dist$quantiles,by="q_fac")
    }else{
      intensities<-obj$mltplx_intensity$intensities%>%
        as.data.frame()
      joined_q<- calc_qfac(q_probs,intensities,mask_type)$joined_q
      joined_q$slide_id<-obj$slide_id
      joined_q
    }
  }) %>%
    mutate(
      q_fac_for_plot = map2_chr(p1, p2, ~ paste0(.x, "-", .y)) %>% as.factor()
    )

  types <- sort(unique(unlist(lapply(objs, function(obj) obj$mltplx_image$cell_types))))
  lapply(objs, function(obj) {
    d <- df[df$slide_id == obj$slide_id, ]
    background <- geom_tile(data = d, aes(X, Y, fill = q_fac_for_plot), inherit.aes = FALSE)
    slide_plot(obj$mltplx_image, obj$slide_id, types = types, background = background) +
      scale_fill_grey(start = 0.2, end = 0.8, name = paste("Quantile of", mask_type)) +
      ggtitle(paste("Quantile intensity plot for slide id", obj$slide_id))
  })
}
