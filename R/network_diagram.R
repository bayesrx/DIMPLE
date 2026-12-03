#' Convert a cell-type distance matrix to a weighted graph
#' @param object A MltplxDist.
#' @param ... Passed to the method.
#' @export
as_graph <- function(object, ...) UseMethod("as_graph")

#' @rdname as_graph
#' @param invert_dist Use one minus distance for the edge weight.
#' @param net_threshold Minimum absolute original distance to retain.
#' @param symmetric Use the upper triangle. By default, use the stored symmetry setting
#'   or infer it from the matrix for older objects. FALSE retains directed distances.
#' @param diag Include unit self-similarities (or finite raw diagonal weights).
#' @export
as_graph.MltplxDist <- function(object, ..., invert_dist = TRUE, net_threshold = 0,
                                symmetric = NULL, diag = TRUE) {
  d <- object$dist
  if (is.null(symmetric)) symmetric <- object$symmetric
  if (is.null(symmetric)) {
    symmetric <- !any(is.finite(d[lower.tri(d)])) || isTRUE(all.equal(d, t(d)))
  }
  keep <- is.finite(d) & abs(d) >= net_threshold
  weights <- if (invert_dist) 1 - d else d
  weights[!keep] <- 0
  if (invert_dist && diag) diag(weights) <- 1
  igraph::graph_from_adjacency_matrix(weights, weighted = TRUE, diag = diag,
                                      mode = if (symmetric) "upper" else "directed")
}

#' Group marker labels into families
#' @param type Marker labels.
#' @param .rm.class Character classes to remove.
#' @export
cell_pattern <- function(type, .rm.class = c("[:digit:]", "[:punct:]")) {
  if (!length(.rm.class)) return(as.character(type))
  gsub(paste0("[", paste0(.rm.class, collapse = ""), "]"), "", type)
}

#' Draw a cell-type network
#' @param g An igraph with named vertices and weighted edges.
#' @param layout A ggraph layout. The default uses stress, with a circle for
#'   graphs with fewer than three nodes or no between-type edges.
#' @param style A ggraph edge geometry compatible with the chosen layout.
#' @param node.points,node.labels Draw node points and repelled labels.
#' @param edge.color Edge colour.
#' @param node.counts Optional named vector of cell counts. When supplied, size
#'   nodes by log1p(count) instead of weighted eigenvector centrality.
#' @export
network_diagram <- function(g, layout = "stress", style = ggraph::geom_edge_link,
                            node.points = TRUE, node.labels = TRUE, edge.color = "gray50",
                            node.counts = NULL) {
  g <- prepare_network(g, node.points, node.counts)
  layout <- network_layout(g, layout)
  draw_network(g, layout, style, node.points, node.labels, edge.color)
}

network_layout <- function(g, layout) {
  if (identical(layout, "stress") && (!igraph::ecount(g) || igraph::vcount(g) < 3)) return("circle")
  layout
}

prepare_network <- function(g, node.points, node.counts) {
  # Self-similarities do not describe relationships between cell types.
  g <- igraph::delete_edges(g, which(igraph::which_loop(g)))
  strength <- abs(igraph::edge_attr(g, "weight"))
  if ("weight" %in% igraph::edge_attr_names(g)) g <- igraph::delete_edge_attr(g, "weight")
  g <- igraph::set_edge_attr(g, "strength", value = strength)
  if (node.points) {
    scores <- if (!is.null(node.counts)) {
      counts <- node.counts[igraph::V(g)$name]
      if (any(!is.finite(counts) | counts < 0)) stop("Supply a nonnegative count for every vertex.")
      log1p(counts)
    } else if (igraph::ecount(g)) {
      igraph::eigen_centrality(g, directed = FALSE, weights = strength)$vector
    } else rep(0, igraph::vcount(g))
    g <- igraph::set_vertex_attr(g, "node_size", value = unname(scores))
    g <- igraph::set_vertex_attr(g, "family", value = cell_pattern(igraph::V(g)$name))
  }
  igraph::set_vertex_attr(g, "cell_label", value = igraph::V(g)$name)
}

draw_network <- function(g, layout, style, node.points, node.labels, edge.color) {
  p <- ggraph::ggraph(g, layout = layout) + ggplot2::theme_void()
  if (igraph::ecount(g)) {
    p <- p + style(ggplot2::aes(edge_width = strength, edge_alpha = strength),
                   colour = edge.color) +
      ggraph::scale_edge_width_continuous(name = "Edge strength", range = c(0.35, 2.2)) +
      ggraph::scale_edge_alpha_continuous(range = c(0.35, 0.85), guide = "none")
  }
  if (node.points) {
    bold <- c("#7F3C8D", "#11A579", "#3969AC", "#F2B701", "#E73F74", "#80BA5A",
              "#E68310", "#008695", "#CF1C90", "#F97B72", "#4B4B8F", "#A5AA99")
    p <- p + ggraph::geom_node_point(ggplot2::aes(size = node_size, colour = family)) +
      ggplot2::scale_colour_manual(values = slide_colours(bold, length(unique(igraph::V(g)$family)))) +
      ggplot2::guides(colour = "none", size = "none")
  }
  if (node.labels) {
    p <- p + ggraph::geom_node_label(ggplot2::aes(label = cell_label), repel = TRUE,
                                     label.size = 0, alpha = 0.5)
  }
  p
}

quantile_network <- function(qdist, net_threshold, invert_dist, node.counts, node.labels) {
  arr <- qdist$quantile_dist_array
  ids <- seq_len(dim(arr)[3])
  bounds <- qdist$quantiles
  labels <- paste(bounds$p1, bounds$p2, sep = "-")
  graphs <- lapply(ids, function(i) {
    mat <- matrix(arr[, , i], nrow = dim(arr)[1], dimnames = dimnames(arr)[1:2])
    d <- structure(list(dist = mat), class = "MltplxDist")
    g <- as_graph(d, diag = FALSE, net_threshold = net_threshold, invert_dist = invert_dist)
    g <- prepare_network(g, TRUE, node.counts)
    g <- igraph::set_vertex_attr(g, "interval_id", value = rep(i, igraph::vcount(g)))
    igraph::delete_vertex_attr(g, "name")
  })
  # A single layout and shared scales make the same cell types comparable across panels.
  edges <- Reduce(`|`, lapply(graphs, function(g) as.matrix(igraph::as_adjacency_matrix(g, sparse = FALSE)) != 0))
  topology <- igraph::graph_from_adjacency_matrix(edges | t(edges), mode = "undirected", diag = FALSE)
  coords <- ggraph::create_layout(topology, layout = network_layout(topology, "stress"))
  g <- igraph::disjoint_union(graphs)
  xy <- as.matrix(coords[rep(seq_len(nrow(coords)), times = length(ids)), c("x", "y")])
  draw_network(g, xy, ggraph::geom_edge_link, TRUE, node.labels, "gray50") +
    ggraph::facet_nodes(~ interval_id, labeller = ggplot2::as_labeller(stats::setNames(labels, ids))) +
    ggplot2::theme(strip.text = ggplot2::element_text(face = "bold"))
}
