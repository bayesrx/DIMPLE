#' Creates new `MltplxImage` object.
#'
#' @param x X coordinates of cells
#' @param y Y coordinates of cells
#' @param xrange vector of size 2 with range of x-coordinates. If NULL, will default to c(min(x),max(x))
#' @param yrange vector of size 2 with range of y-coordinates. If NULL, will default to c(min(y),max(y))
#' @param marks Cell types
#' @param window Optional; object of class `owin` from spatstat.geom
#' representing window of point process
#' @return `MltplxImage` object
#' @importFrom spatstat.geom ppp owin as.ppp
#' @export
new_MltplxImage = function(x, y, marks, xrange = NULL, yrange = NULL,
                           window = NULL){
  if(is.null(window)){
    if(!is.null(xrange)){
      if(length(x) > 0){
        stopifnot("X-coordinates of cells must be within xrange!"=all(
            xrange[1] <= min(x), max(x) <= xrange[2]
          )
        )
      }
    }else{
      xrange <- c(min(x),max(x))
    }

    if(!is.null(yrange)){
      if(length(y) > 0){
        stopifnot("Y-coordinates of cells must be within yrange!"=all(
            yrange[1] <= min(y), max(y) <= yrange[2]
          )
        )
      }
    }else{
      yrange <- c(min(y),max(y))
    }
    window = owin(xrange, yrange)
  }else{
    if(!inherits(window, "owin"))
      stop("`window` argument must be of class `owin` from `spatstat.geom`")
  }


  ppp = ppp(x = x, y = y, marks = factor(marks),
            window = window)

  structure(
    list(
      ppp = ppp,
      cell_types = levels(ppp$marks)
    ),
    class = "MltplxImage"
  )
}

#' @export
print.MltplxImage = function(x, ...) {
  im <- x
  cat("MltplxImage object with", im$ppp$n, "cells\n")
  cell_type_str = paste0(im$cell_types, collapse = ", ")
  cat(length(im$cell_types), "cell types:", cell_type_str, "\n")
}

#' @export
as.ppp.MltplxImage = function(X, ...) {
  im <- X
  return(im$ppp)
}

#' @export
as_tibble.MltplxImage = function(x, ...) {
  im <- x
  return(
    tibble(
      x = im$ppp$x,
      y = im$ppp$y,
      `Cell Type` = im$ppp$marks
    )
  )
}

#' @export
plot.MltplxImage = function(x, ...) {
  im <- x
  print(slide_plot(im, ...))
}

slide_colours <- function(palette, n) {
  if (n <= length(palette)) return(palette[seq_len(n)])
  grDevices::colorRampPalette(palette)(n)
}

slide_plot <- function(im, id = NULL, types = im$cell_types, background = NULL, ...) {
  safe <- c("#88CCEE", "#CC6677", "#DDCC77", "#117733", "#332288", "#AA4499",
            "#44AA99", "#999933", "#882255", "#661100", "#6699CC", "#888888")
  ggplot(as_tibble(im), aes(x, y, colour = `Cell Type`)) +
    background +
    geom_point(size = 0.4) +
    scale_colour_manual(values = slide_colours(safe, length(types)), limits = types,
                        drop = FALSE, name = NULL) +
    coord_fixed(xlim = im$ppp$window$xrange, ylim = im$ppp$window$yrange) +
    labs(title = if (is.null(id)) "Unnamed Slide" else paste("Slide", id),
         x = "x", y = "y", colour = "Cell Type") +
    guides(colour = guide_legend(override.aes = list(size = 4))) +
    theme_bw(base_family = "serif") +
    theme(text = element_text(colour = "#22211d"), panel.grid = element_blank(),
          strip.background = element_blank(), axis.title = element_blank(),
          axis.text = element_blank(), axis.ticks = element_blank(),
          plot.title = element_text(face = "bold", size = 8.5),
          legend.text = element_text(size = 7.5), legend.position = "bottom")
}
