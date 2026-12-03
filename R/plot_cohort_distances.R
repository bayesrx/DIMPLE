#' Plot cohort distances for a pair of cell types
#'
#' Plot one mean distance per patient when patient identifiers are available, or one distance per slide otherwise.
#' @param exp A MltplxExperiment with pairwise distances.
#' @param first_type First cell type in the distance pair.
#' @param second_type Second cell type in the distance pair.
#' @param grouping_var Optional metadata column for stratification.
#' @return A ggplot object.
#' @export
plot_cohort_distances <- function(exp, first_type, second_type, grouping_var = NULL) {
  draw_cohort(exp, cohort_rows(exp, first_type, second_type, grouping_var))
}

cohort_rows <- function(exp, first_type, second_type, grouping_var = NULL) {
  grouping_valid <- !is.null(grouping_var)
  data <- DIMPLE::dist_to_df(exp, reduce_symmetric = TRUE) %>%
    dplyr::mutate(
      type1 = as.character(type1),
      type2 = as.character(type2)
    ) %>%
    dplyr::filter(
      type1 == .env$first_type,
      type2 == .env$second_type,
      is.finite(dist)
    )

  if ("patient_id" %in% names(data)) {
    if (grouping_valid) {
      data <- data %>%
        dplyr::filter(!is.na(.data[[grouping_var]])) %>%
        dplyr::group_by(patient_id, .data[[grouping_var]]) %>%
        dplyr::summarise(dist = mean(dist, na.rm = TRUE), .groups = "drop")
    } else {
      data <- data %>%
        dplyr::group_by(patient_id) %>%
        dplyr::summarise(dist = mean(dist, na.rm = TRUE), .groups = "drop")
    }
    attr(data, "observation_unit") <- "patients"
  } else {
    attr(data, "observation_unit") <- "slides"
  }

  attr(data, "type1") <- first_type
  attr(data, "type2") <- second_type
  attr(data, "grouping_var") <- if (grouping_valid) grouping_var else NULL
  data
}

draw_cohort <- function(exp, data) {
  type1 <- attr(data, "type1")
  type2 <- attr(data, "type2")
  grouping_var <- attr(data, "grouping_var")
  observation_unit <- attr(data, "observation_unit")

  if (!nrow(data)) stop("No distance observations are available for this pair.")

  if (!is.null(grouping_var)) {
    plot_df <- data %>%
      dplyr::filter(!is.na(.data[[grouping_var]])) %>%
      dplyr::mutate(.cohort_group = as.factor(.data[[grouping_var]]))

    if (!nrow(plot_df)) stop("No observations are available for this stratification.")

    ggplot(plot_df, aes(x = .cohort_group, y = dist, fill = .cohort_group)) +
      geom_boxplot(width = 0.58, alpha = 0.82, outlier.shape = NA) +
      geom_jitter(width = 0.11, alpha = 0.35, size = 1.8, colour = "#294656") +
      scale_fill_viridis_d(option = "C", end = 0.82) +
      labs(
        title = paste(type1, "and", type2, "distance by", grouping_var),
        subtitle = paste(format(nrow(plot_df), big.mark = ","), observation_unit, "shown"),
        x = grouping_var,
        y = paste0("Distance", if (!is.null(exp$dist_metric_name)) paste0(" (", exp$dist_metric_name, ")") else "")
      ) +
      guides(fill = "none")
  } else {
    plot_df <- data %>%
      dplyr::mutate(.cohort_group = factor("All observations"))

    ggplot(plot_df, aes(x = .cohort_group, y = dist)) +
      geom_boxplot(width = 0.34, fill = "#4f889d", colour = "#244b60", alpha = 0.86, outlier.shape = NA) +
      geom_jitter(width = 0.08, alpha = 0.38, size = 1.9, colour = "#294656") +
      labs(
        title = paste("Distance between", type1, "and", type2),
        subtitle = paste(format(nrow(plot_df), big.mark = ","), observation_unit, "shown"),
        x = NULL,
        y = paste0("Distance", if (!is.null(exp$dist_metric_name)) paste0(" (", exp$dist_metric_name, ")") else "")
      )
  }
}
