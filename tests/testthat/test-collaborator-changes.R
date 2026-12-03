test_that("slide iteration, counts and concatenation agree with slide indexing", {
  exp <- new_MltplxExperiment(rep(1:6, 2), rep(6:1, 2),
                              rep(c("CD4+", "CD8+"), each = 6),
                              rep(c("A", "B"), each = 6))
  expect_length(exp, 2)
  expect_identical(lapply(exp, function(x) x$slide_id), list("A", "B"))
  expect_equal(cell_type_counts(exp)[["CD8+"]], c(0L, 6L))
  expect_equal(tibble::as_tibble(exp[[1]])[["count_CD8+"]], 0L)
  expect_named(tibble::as_tibble(exp[[1]], include_counts = FALSE), "slide_id")
  expect_equal(tibble::as_tibble(exp, include_counts = TRUE)[["count_CD8+"]], c(0L, 6L))
  expect_equal(c(filter_MltplxExp(exp, "B"), filter_MltplxExp(exp, "A"))$slide_ids, c("B", "A"))
  expect_error(c(exp, exp), "unique")
  expect_equal(vapply(plot_ppp(exp, c("B", "A")), function(p) p$labels$title, character(1)),
               c("Slide B", "Slide A"))
})

test_that("network conversion preserves true zero distances, missing edges and isolated vertices", {
  mat <- matrix(NA_real_, 3, 3, dimnames = rep(list(c("CD4+", "CD8+", "B")), 2))
  mat[1, 2] <- 0
  d <- structure(list(dist = mat), class = "MltplxDist")
  g <- as_graph(d, diag = FALSE)
  expect_equal(igraph::vcount(g), 3)
  expect_equal(igraph::ecount(g), 1)
  expect_equal(igraph::E(g)$weight, 1)
  expect_equal(cell_pattern(igraph::V(g)$name), c("CD", "CD", "B"))
  expect_no_error(ggplot2::ggplotGrob(network_diagram(g)))
  expect_no_error(ggplot2::ggplotGrob(network_diagram(as_graph(d, net_threshold = 1))))
  d$dist[2, 1] <- 0.7
  directed <- as_graph(d, diag = FALSE)
  expect_true(igraph::is_directed(directed))
  expect_equal(sort(igraph::E(directed)$weight), c(0.3, 1))
})

test_that("mixed models use slide-level observations and retain group inference", {
  skip_if_not_installed("lmerTest")
  exp <- add_mltplx_metadata(build_mltplx_exp(1800, seed = 18, n_slides = 24), n_patients = 12)
  exp <- update_dist(update_intensity(exp, ps = 10, bw = 15))
  expect_identical(exp$dist_metric_name, "jsd")
  fit <- lm_dist(exp, "group", method = "lmer", adjust_counts = FALSE)
  d <- dist_to_df(exp, reduce_symmetric = TRUE)
  d <- d[d$type1 == fit$type1[1] & d$type2 == fit$type2[1], ]
  reference <- coef(summary(lmerTest::lmer(dist ~ group + (1 | patient_id), data = d)))
  expect_equal(fit$estimate[1], unname(reference[2, "Estimate"]))
  expect_equal(fit$p.value[1], unname(reference[2, "Pr(>|t|)"]))
})

test_that("quantile networks retain interval order and use the slide network weights", {
  types <- c("CD4+", "CD8+", "Tumor")
  a <- array(NA_real_, c(3, 3, 3), dimnames = list(types, types, NULL))
  a[1, 2, 1] <- 0
  a[1, 3, 3] <- 0.25
  obj <- structure(list(slide_id = "slide",
    quantile_dist = list(mask_type = "Tumor", quantile_dist_array = a,
                         quantiles = data.frame(p1 = c(80, 10, 40), p2 = c(90, 20, 50)))),
    class = "MltplxObject")
  p <- plot_qdist_matrix(obj, mode = "network")
  built <- ggplot2::ggplot_build(p)
  expect_equal(nrow(built$layout$layout), 3L)
  expect_equal(unique(as.integer(built$data[[1]]$PANEL)), c(1L, 3L))
  expect_equal(sort(unique(igraph::E(attr(p$data, "graph"))$strength)), c(.75, 1))
  expect_equal(p$data$x[1:3], p$data$x[4:6])
  expect_no_error(ggplot2::ggplotGrob(p))
  expect_no_error(ggplot2::ggplotGrob(plot_qdist_matrix(obj, mode = "network", net_threshold = 2)))
})
