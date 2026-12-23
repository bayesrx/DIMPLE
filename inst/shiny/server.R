library(shiny)
library(ggplot2)
library(dplyr)
library(tidyr)
library(purrr)
library(waiter)
library(DIMPLE)

options(shiny.maxRequestSize = 100000 * 1024^2)

function(input, output, session) {

  full_app <- isTRUE(getOption("DIMPLE.full_app", FALSE))

  app_theme <- function() {
    theme_minimal(base_size = 13) +
      theme(
        plot.title = element_text(face = "bold", colour = "#16324f", size = 15),
        plot.subtitle = element_text(colour = "#6d7e8a", size = 11),
        axis.title = element_text(face = "bold", colour = "#405a69"),
        axis.text = element_text(colour = "#536d7c"),
        legend.position = "right",
        legend.title = element_text(face = "bold"),
        panel.grid.minor = element_blank(),
        panel.grid.major = element_line(colour = "#e8eef2", linewidth = 0.35),
        plot.background = element_rect(fill = "white", colour = NA),
        panel.background = element_rect(fill = "white", colour = NA)
      )
  }
  theme_set(app_theme())

  get_cell_types <- function(exp) {
    sort(unique(unlist(lapply(exp, function(obj) {
      obj$mltplx_image$cell_types
    }))))
  }

  has_quantile_dist <- function(exp) {
    id <- input$slide_ids_to_plot_mask
    if (is.null(id) || !id %in% exp$slide_ids) return(FALSE)
    q <- exp[[match(id, exp$slide_ids)]]$quantile_dist
    is.list(q) && !is.null(q$quantile_dist_array)
  }

  metric_card <- function(label, value, detail = NULL) {
    div(
      class = "metric-card",
      span(label, class = "metric-label"),
      span(value, class = "metric-value"),
      if (!is.null(detail)) span(detail, class = "metric-detail")
    )
  }

  has_intensities <- function(exp) {
    length(exp$mltplx_objects) > 0 &&
      !is.null(exp$ps) &&
      !is.null(exp$bw) &&
      all(vapply(exp$mltplx_objects, function(obj) {
        !is.null(obj$mltplx_intensity)
      }, logical(1)))
  }

  experiment <- reactiveVal(NULL)

  session$onFlushed(function() shinyjs::enable("exampledata"), once = TRUE)

  observeEvent(input$file1, {
    tryCatch({
      objects <- lapply(input$file1$datapath, readRDS)
      if (!all(vapply(objects, inherits, logical(1), "MltplxExperiment"))) {
        stop("Each file must contain a MltplxExperiment.")
      }
      experiment(if (length(objects) == 1L) objects[[1]] else do.call(c, objects))
    }, error = function(e) showNotification(conditionMessage(e), type = "error"))
  })

  load_lung_example <- function() {
    filename <- "lung_experiment_10_30_jsd_qdist.RDS"
    url <- paste0("https://github.com/bayesrx/DIMPLE/releases/download/lung-data-v1/", filename)
    sha256 <- "75a4beaac18d0dc0789507b491061d4a270a674e76cf9c34b6eea8f7c72e583b"
    cache_dir <- file.path(tools::R_user_dir("DIMPLE", which = "cache"), "shiny")
    dir.create(cache_dir, recursive = TRUE, showWarnings = FALSE)
    if (file.access(cache_dir, 2) != 0L) cache_dir <- tempdir()
    cached <- file.path(cache_dir, filename)

    read_example <- function(path) {
      obj <- readRDS(path)
      if (!inherits(obj, "MltplxExperiment")) stop("Invalid example experiment.")
      obj
    }

    if (file.exists(cached)) {
      obj <- tryCatch(read_example(cached), error = function(e) NULL)
      if (!is.null(obj)) return(obj)
      unlink(cached)
    }

    tmp <- tempfile("dimple-lung-", tmpdir = cache_dir)
    on.exit(unlink(tmp), add = TRUE)
    old_timeout <- options(timeout = max(600, getOption("timeout", 60)))
    on.exit(options(old_timeout), add = TRUE)
    for (attempt in 1:2) {
      setProgress(value = 0.1, detail = if (attempt == 1L) "Downloading 121 MB from GitHub" else "Retrying download")
      error <- tryCatch({
        status <- utils::download.file(url, tmp, mode = "wb", quiet = TRUE)
        if (status != 0L) stop("GitHub download failed.")
        setProgress(value = 0.8, detail = "Verifying downloaded data")
        if (digest::digest(file = tmp, algo = "sha256") != sha256) stop("File checksum mismatch.")
        NULL
      }, error = conditionMessage)
      if (is.null(error)) break
      if (attempt == 2L) stop(error, call. = FALSE)
    }
    setProgress(value = 0.9, detail = "Reading example experiment")
    obj <- read_example(tmp)
    if (!file.exists(cached)) file.rename(tmp, cached)
    obj
  }

  observeEvent(input$exampledata, {
    tryCatch(
      withProgress(message = "Loading lung cancer example", value = 0, {
        experiment(load_lung_example())
      }),
      error = function(e) showNotification(
        paste("Could not load the lung cancer example.", conditionMessage(e)), type = "error"
      )
    )
  })

  output$data_status <- renderUI({
    exp <- experiment()
    if (is.null(exp)) {
      return(div(class = "notice", "No experiment is currently loaded."))
    }

    div(
      class = "status-box",
      strong("Experiment ready"),
      tags$br(),
      paste(format(length(exp), big.mark = ","), "slides loaded")
    )
  })

  observeEvent(experiment(), {
    exp <- experiment()
    req(exp)

    first_slide <- if (length(exp$slide_ids) > 0) exp$slide_ids[[1]] else ""
    updateSelectInput(
      session,
      inputId = "slide_ids_to_plot",
      label = "Slide",
      choices = exp$slide_ids,
      selected = first_slide
    )
    updateSelectInput(
      session,
      inputId = "slide_ids_to_plot_mask",
      label = "Slide",
      choices = exp$slide_ids,
      selected = first_slide
    )
  })

  output$experiment_overview <- renderUI({
    exp <- experiment()
    req(exp)
    cell_types <- get_cell_types(exp)
    total_cells <- sum(vapply(exp$mltplx_objects, function(obj) obj$mltplx_image$ppp$n, numeric(1)))
    n_patients <- if (!is.null(exp$metadata) && "patient_id" %in% names(exp$metadata)) {
      dplyr::n_distinct(exp$metadata$patient_id)
    } else {
      NA_integer_
    }

    div(
      class = "metric-grid",
      metric_card("Slides", format(length(exp), big.mark = ",")),
      metric_card("Cells", format(total_cells, big.mark = ",")),
      metric_card("Cell types", format(length(cell_types), big.mark = ",")),
      metric_card(
        if (is.na(n_patients)) "Metadata" else "Patients",
        if (is.na(n_patients)) {
          if (is.null(exp$metadata)) "None" else format(nrow(exp$metadata), big.mark = ",")
        } else {
          format(n_patients, big.mark = ",")
        },
        if (is.na(n_patients) && !is.null(exp$metadata)) "metadata rows" else NULL
      )
    )
  })

  ppplot <- function() {
    req(experiment())
    req(input$slide_ids_to_plot)
    plot_ppp(experiment(), input$slide_ids_to_plot)[[1]]
  }

  # Use R expressions so user-supplied labels are quoted as data in exported code.
  show_code <- function(expr) {
    first_plot <- identical(expr[[1L]], as.name("[["))
    if (first_plot) expr <- expr[[2L]]
    args <- as.list(expr)[-1L]
    values <- vapply(args, function(x) paste(deparse(x), collapse = "\n  "), character(1))
    labels <- names(args)
    if (!is.null(labels)) {
      named <- nzchar(labels)
      values[named] <- paste0(labels[named], " = ", values[named])
    }
    fun <- paste(deparse(expr[[1L]]), collapse = "")
    end <- if (first_plot) ")[[1]]" else ")"
    line <- paste0(fun, "(", paste(values, collapse = ", "), end)
    if (nchar(line) <= 80L && !grepl("\n", line)) return(line)
    paste0(fun, "(\n  ", paste(values, collapse = ",\n  "), "\n", end)
  }
  output$ppplot_code <- renderText(show_code(bquote(DIMPLE::plot_ppp(exp, slide_ids = .(req(input$slide_ids_to_plot)))[[1]])))
  output$intensity_plot_code <- renderText(show_code(bquote(
    DIMPLE::plot_intensity_surface(exp, slide_ids = .(req(input$slide_ids_to_plot)),
                           types = .(req(input$cell_types_to_plot)))[[1]]
  )))
  matrix_call <- function(quantile = FALSE) {
    prefix <- if (quantile) "dm_plot_mode_qdist" else "dm_plot_mode"
    mode <- req(input[[prefix]])
    id <- req(if (quantile) input$slide_ids_to_plot_mask else input$slide_ids_to_plot)
    fun <- if (quantile) quote(DIMPLE::plot_qdist_matrix) else quote(DIMPLE::plot_dist_matrix)
    args <- list(quote(exp), slide_ids = id, mode = mode)
    if (identical(mode, "network")) {
      cutoff <- input[[paste0(prefix, "_threshold")]]
      if (!is.null(cutoff)) {
        validate(need(is.finite(cutoff) && cutoff >= 0, "Enter a nonnegative threshold."))
        args$net_threshold <- cutoff
      }
      args$invert_dist <- !identical(input[[paste0(prefix, "_weight")]], "raw")
      args$node.labels <- !identical(input[[paste0(prefix, "_labels")]], FALSE)
      if (identical(input[[paste0(prefix, "_size")]], "counts")) {
        args$node.counts <- bquote({
          counts <- DIMPLE::cell_type_counts(exp[[match(.(id), exp$slide_ids)]])
          unlist(counts[setdiff(names(counts), "slide_id")])
        })
      }
    }
    expr <- as.call(c(list(fun), args))
    bquote(.(expr)[[1]])
  }
  output$dm_plot_code <- renderText(show_code(matrix_call()))
  output$quantile_dm_plot_code <- renderText(show_code(matrix_call(TRUE)))
  output$quantile_mask_plot_code <- renderText({
    id <- req(input$slide_ids_to_plot_mask)
    q <- req(filter_MltplxExp(experiment(), id)[[1]]$quantile_dist)
    req(is.list(q))
    show_code(bquote(DIMPLE::plot_quantile_intensity_surface(exp, mask_type = .(q$mask_type),
      q_probs = data.frame(from = .(q$quantiles[[3]]), to = .(q$quantiles[[4]])), slide_ids = .(id))[[1]]))
  })
  output$cohort_plot_code <- renderText({
    rows <- cohort_distance_data()
    show_code(bquote(DIMPLE::plot_cohort_distances(exp,
      first_type = .(attr(rows, "type1")), second_type = .(attr(rows, "type2")),
      grouping_var = .(attr(rows, "grouping_var")))))
  })
  output$cohort_regression_heatmap_code <- renderText({
    paste0("results <- ", show_code(regression_model_call()), "\n",
           'DIMPLE::plot_dist_regression_heatmap(results, p_val_col = "p.adj")')
  })

  output$ppplot <- renderPlot({
    ppplot()
  })

  selected_experiment <- reactive({
    req(experiment())
    req(input$slide_ids_to_plot)
    exp1 <- filter_MltplxExp(experiment(), input$slide_ids_to_plot)
    cell_types <- get_cell_types(exp1)
    default_types <- if (length(cell_types) > 0) cell_types[[1]] else character(0)

    updateSelectInput(
      session,
      inputId = "cell_types_to_plot",
      label = "Cell types for intensity surface",
      choices = cell_types,
      selected = default_types
    )

    exp1
  })

  intensity_plot <- function() {
    req(selected_experiment())
    req(input$slide_ids_to_plot)
    req(input$cell_types_to_plot)
    plot_intensity_surface(
      experiment(),
      types = input$cell_types_to_plot,
      slide_ids = input$slide_ids_to_plot
    )[[1]]
  }

  output$intensity_plot <- renderPlot({
    intensity_plot()
  })

  dm_plot <- function() {
    exp <- req(experiment())
    eval(matrix_call())
  }

  output$dm_plot <- renderPlot({
    dm_plot()
  })

  output$save_pp <- downloadHandler(
    filename = "cell_locations.pdf",
    content = function(file) {
      ggsave(file, plot = ppplot(), width = 8, height = 6)
    }
  )

  output$save_int <- downloadHandler(
    filename = "intensity_surface.pdf",
    content = function(file) {
      ggsave(file, plot = intensity_plot(), width = 8, height = 6)
    }
  )

  output$save_dm <- downloadHandler(
    filename = "distance_matrix.pdf",
    content = function(file) {
      ggsave(file, plot = dm_plot(), width = 8, height = 6)
    }
  )

  cohort_data <- reactive({
    exp <- experiment()
    req(exp)
    req(exp$metadata)

    metadata <- as.data.frame(exp$metadata)
    if ("patient_id" %in% names(metadata)) {
      metadata <- dplyr::distinct(metadata, patient_id, .keep_all = TRUE)
    }
    metadata
  })

  cohort_pair_table <- reactive({
    exp <- experiment()
    req(exp)
    req(!is.null(exp$dist_metric_name))

    distances <- DIMPLE::dist_to_df(exp, reduce_symmetric = TRUE) %>%
      dplyr::mutate(
        type1 = as.character(type1),
        type2 = as.character(type2)
      ) %>%
      dplyr::filter(type1 != type2) %>%
      dplyr::distinct(type1, type2) %>%
      dplyr::arrange(type1, type2) %>%
      dplyr::mutate(
        pair_id = as.character(dplyr::row_number()),
        pair_label = paste(type1, type2, sep = " - ")
      )

    distances
  })

  observe({
    exp <- experiment()
    req(exp)

    if (!is.null(exp$metadata)) {
      metadata_names <- names(exp$metadata)
      identifier_names <- intersect(c("slide_id", "patient_id"), metadata_names)
      variable_choices <- setdiff(metadata_names, identifier_names)

      group_choices <- variable_choices[vapply(
        exp$metadata[variable_choices],
        function(x) {
          values <- x[!is.na(x)]
          n_unique <- dplyr::n_distinct(values)
          is.factor(x) || is.character(x) || is.logical(x) || n_unique <= 10
        },
        logical(1)
      )]

      current_group <- isolate(input$cohort_group)
      selected_group <- if (!is.null(current_group) && current_group %in% group_choices) {
        current_group
      } else if (length(group_choices) > 0) {
        group_choices[[1]]
      } else {
        ""
      }

      updateSelectInput(
        session,
        inputId = "cohort_group",
        label = "Stratify by",
        choices = c("None" = "", group_choices),
        selected = selected_group
      )
    }

    if (!is.null(exp$dist_metric_name)) {
      pairs <- cohort_pair_table()
      if (nrow(pairs) > 0) {
        pair_choices <- stats::setNames(pairs$pair_id, pairs$pair_label)
        current_pair <- isolate(input$cohort_pair)
        selected_pair <- if (!is.null(current_pair) && current_pair %in% pairs$pair_id) {
          current_pair
        } else {
          pairs$pair_id[[1]]
        }

        updateSelectInput(
          session,
          inputId = "cohort_pair",
          label = "Cell-type pair",
          choices = pair_choices,
          selected = selected_pair
        )
      } else {
        updateSelectInput(
          session,
          inputId = "cohort_pair",
          label = "Cell-type pair",
          choices = character(0),
          selected = character(0)
        )
      }
    }
  })

  output$cohort_notice <- renderUI({
    exp <- experiment()
    req(exp)

    if (is.null(exp$metadata)) {
      return(div(
        class = "notice",
        strong("No cohort metadata is attached to this experiment."),
        tags$br(),
        "Cohort comparisons require slide- or patient-level metadata."
      ))
    }

    if (is.null(exp$dist_metric_name)) {
      return(div(
        class = "notice",
        strong("No distance matrices are available."),
        tags$br(),
        "Use the Compute Distances tab to generate pairwise distances before viewing cohort summaries."
      ))
    }

    pairs <- cohort_pair_table()
    if (nrow(pairs) == 0) {
      div(
        class = "notice",
        "No between-cell-type distance pairs are available in this experiment."
      )
    }
  })

  output$cohort_overview <- renderUI({
    exp <- experiment()
    req(exp$metadata)
    cohort <- cohort_data()
    n_patients <- if ("patient_id" %in% names(exp$metadata)) {
      dplyr::n_distinct(exp$metadata$patient_id)
    } else {
      nrow(cohort)
    }
    missing_cells <- sum(is.na(cohort))
    total_cells <- nrow(cohort) * ncol(cohort)
    completeness <- if (total_cells > 0) 100 * (1 - missing_cells / total_cells) else 100

    div(
      class = "metric-grid",
      metric_card("Patients", format(n_patients, big.mark = ","), if (!"patient_id" %in% names(exp$metadata)) "metadata records" else NULL),
      metric_card("Slides", format(length(exp), big.mark = ",")),
      metric_card("Metadata fields", format(ncol(exp$metadata), big.mark = ",")),
      metric_card("Completeness", paste0(format(round(completeness, 1), nsmall = 1), "%"), "non-missing patient-level values")
    )
  })

  output$metadata_preview <- renderTable({
    exp <- experiment()
    req(exp$metadata)
    utils::head(exp$metadata, 8)
  }, striped = FALSE, bordered = FALSE, spacing = "s", rownames = FALSE)

  cohort_distance_data <- reactive({
    exp <- experiment()
    req(exp)
    req(exp$metadata)
    req(!is.null(exp$dist_metric_name))
    req(input$cohort_pair)

    pairs <- cohort_pair_table()
    pair <- pairs[pairs$pair_id == input$cohort_pair, , drop = FALSE]
    req(nrow(pair) == 1)

    grouping_var <- input$cohort_group
    grouping_valid <- !is.null(grouping_var) && nzchar(grouping_var) && grouping_var %in% names(exp$metadata)

    DIMPLE:::cohort_rows(exp, pair$type1[[1]], pair$type2[[1]], if (grouping_valid) grouping_var)
  })

  output$cohort_distance_summary <- renderTable({
    data <- cohort_distance_data()
    validate(need(nrow(data) > 0, "No distance observations are available for this pair."))
    grouping_var <- attr(data, "grouping_var")
    observation_unit <- attr(data, "observation_unit")

    summarize_distances <- function(df) {
      q <- stats::quantile(df$dist, probs = c(0.25, 0.75), na.rm = TRUE, names = FALSE)
      dplyr::tibble(
        N = nrow(df),
        Mean = mean(df$dist, na.rm = TRUE),
        SD = stats::sd(df$dist, na.rm = TRUE),
        Median = stats::median(df$dist, na.rm = TRUE),
        Q1 = q[[1]],
        Q3 = q[[2]]
      )
    }

    if (!is.null(grouping_var)) {
      result <- data %>%
        dplyr::group_by(.data[[grouping_var]]) %>%
        dplyr::group_modify(~ summarize_distances(.x)) %>%
        dplyr::ungroup()
      names(result)[[1]] <- grouping_var
    } else {
      result <- summarize_distances(data)
    }

    numeric_cols <- vapply(result, is.numeric, logical(1))
    numeric_names <- names(result)[numeric_cols]
    numeric_names <- setdiff(numeric_names, "N")
    result[numeric_names] <- lapply(result[numeric_names], function(x) round(x, 3))
    names(result)[names(result) == "N"] <- paste0("N ", observation_unit)
    result
  }, striped = FALSE, bordered = FALSE, spacing = "s", rownames = FALSE)

  cohort_plot <- function() DIMPLE:::draw_cohort(experiment(), cohort_distance_data())

  output$cohort_plot <- renderPlot({
    cohort_plot()
  })

  output$save_cohort_plot <- downloadHandler(
    filename = "cohort_pairwise_distance.pdf",
    content = function(file) {
      ggsave(file, plot = cohort_plot(), width = 8, height = 6)
    }
  )

  regression_intervals <- reactive({
    exp <- experiment()
    req(exp)
    if (is.null(exp$metadata) || !length(exp$mltplx_objects) ||
        !all(vapply(exp$mltplx_objects, function(obj) {
          is.list(obj$quantile_dist) &&
            !is.null(obj$quantile_dist$quantile_dist_array)
        }, logical(1)))) return(character(0))
    rows <- DIMPLE::qdist_to_df(exp, reduce_symmetric = TRUE)
    unique(as.character(rows$interval))
  })

  observe({
    intervals <- regression_intervals()
    current <- isolate(input$regression_interval)
    selected <- if (!is.null(current) && current %in% intervals) current else
      if (length(intervals)) intervals[[1]] else character(0)
    updateSelectInput(session, "regression_interval", choices = intervals,
                      selected = selected)
  })

  regression_metadata_variables <- reactive({
    exp <- experiment()
    req(exp)
    req(exp$metadata)

    metadata <- as.data.frame(exp$metadata)
    setdiff(names(metadata), intersect(c("slide_id", "patient_id"), names(metadata)))
  })

  regression_group_choices <- reactive({
    exp <- experiment()
    req(exp)
    req(exp$metadata)

    variables <- regression_metadata_variables()
    if (length(variables) == 0) {
      return(character(0))
    }

    variables[vapply(
      exp$metadata[variables],
      function(x) {
        values <- x[!is.na(x)]
        length(values) > 0 && dplyr::n_distinct(values) == 2
      },
      logical(1)
    )]
  })

  observe({
    exp <- experiment()
    req(exp)

    if (is.null(exp$metadata)) {
      updateSelectInput(
        session,
        inputId = "regression_group_factor",
        choices = c("Select a two-level covariate" = ""),
        selected = ""
      )
      updateSelectInput(
        session,
        inputId = "regression_covariates",
        choices = character(0),
        selected = character(0)
      )
      return()
    }

    group_choices <- regression_group_choices()
    current_group <- isolate(input$regression_group_factor)
    selected_group <- if (!is.null(current_group) && current_group %in% group_choices) {
      current_group
    } else if (length(group_choices) > 0) {
      group_choices[[1]]
    } else {
      ""
    }

    updateSelectInput(
      session,
      inputId = "regression_group_factor",
      label = "Covariate to test",
      choices = c("Select a two-level covariate" = "", group_choices),
      selected = selected_group
    )
  })

  observe({
    exp <- experiment()
    req(exp)
    req(exp$metadata)

    variables <- regression_metadata_variables()
    group_factor <- input$regression_group_factor
    covariate_choices <- setdiff(variables, group_factor)
    current_covariates <- isolate(input$regression_covariates)
    selected_covariates <- intersect(current_covariates, covariate_choices)

    updateSelectInput(
      session,
      inputId = "regression_covariates",
      label = "Covariates to adjust for",
      choices = covariate_choices,
      selected = selected_covariates
    )
  })

  output$cohort_regression_notice <- renderUI({
    exp <- experiment()
    req(exp)

    if (is.null(exp$metadata)) {
      return(div(
        class = "notice",
        strong("Regression requires patient metadata."),
        tags$br(),
        "Attach metadata before fitting pairwise regression models."
      ))
    }

    if (identical(input$regression_outcome, "qdist") &&
        !length(regression_intervals())) {
      return(div(
        class = "notice",
        strong("Quantile regression requires quantile distances for every slide."),
        tags$br(),
        "Compute quantile distances before selecting an interval for regression."
      ))
    }

    if (!identical(input$regression_outcome, "qdist") &&
        is.null(exp$dist_metric_name)) {
      return(div(
        class = "notice",
        strong("Regression requires pairwise distances."),
        tags$br(),
        "Compute spatial distances before fitting these models."
      ))
    }

    if (!"patient_id" %in% names(exp$metadata)) {
      return(div(
        class = "notice",
        strong("A patient_id column is required for this regression screen."),
        tags$br(),
        "Patient identifiers are used for clustered standard errors, optional aggregation, and random intercepts."
      ))
    }

    if (length(regression_group_choices()) == 0) {
      return(div(
        class = "notice",
        strong("No eligible two-level covariate was found."),
        tags$br(),
        "The pairwise regression function currently supports a binary grouping variable."
      ))
    }

    NULL
  })

  regression_model_call <- reactive({
    group <- req(input$regression_group_factor)
    method <- req(input$regression_method)
    covs <- intersect(input$regression_covariates,
                      setdiff(regression_metadata_variables(), group))
    agg <- if (identical(method, "lmer")) NULL else switch(
      req(input$regression_agg),
      none = NULL,
      median = quote(function(x) stats::median(x, na.rm = TRUE)),
      mean = quote(function(x) base::mean(x, na.rm = TRUE)),
      max = quote(function(x) base::max(x, na.rm = TRUE)),
      min = quote(function(x) base::min(x, na.rm = TRUE))
    )
    robust <- !identical(method, "lmer") && isTRUE(input$regression_robust_se)
    args <- list(
      quote(exp), group_factor = group, method = method, agg_fun = agg,
      covariates = if (length(covs)) covs else NULL,
      adjust_counts = identical(input$regression_adjust_counts, "yes"),
      counts_transform = if (identical(input$regression_transform, "identity"))
        quote(identity) else quote(log1p),
      robust_se = robust,
      robust_se_type = if (robust) req(input$regression_robust_se_type) else "HC1",
      link = if (identical(method, "quasibinomial")) req(input$regression_link) else "logit"
    )
    fun <- quote(DIMPLE::lm_dist)
    if (identical(input$regression_outcome, "qdist")) {
      fun <- quote(DIMPLE::lm_qdist)
      args$interval <- req(input$regression_interval)
    }
    as.call(c(list(fun), args))
  })

  cohort_regression_results <- reactive({
    exp <- experiment()
    req(exp)
    validate(need(!is.null(exp$metadata), "Regression requires patient metadata."))
    quantile <- identical(input$regression_outcome, "qdist")
    if (quantile) {
      validate(need(length(regression_intervals()) > 0,
                    "Quantile regression requires quantile distances for every slide."))
      validate(need(input$regression_interval %in% regression_intervals(),
                    "Select an available quantile interval."))
    } else {
      validate(need(!is.null(exp$dist_metric_name), "Regression requires pairwise distances."))
    }
    validate(need("patient_id" %in% names(exp$metadata), "Regression requires a patient_id metadata column."))

    group_factor <- input$regression_group_factor
    validate(need(
      !is.null(group_factor) && nzchar(group_factor) && group_factor %in% regression_group_choices(),
      "Select a two-level covariate to test."
    ))

    if (identical(input$regression_method, "quasibinomial")) {
      rows <- if (quantile) DIMPLE::qdist_to_df(exp, reduce_symmetric = TRUE) else
        DIMPLE::dist_to_df(exp, reduce_symmetric = TRUE)
      values <- if (quantile) rows$qdist[rows$interval == input$regression_interval] else rows$dist
      validate(need(any(!is.na(values)) &&
                      all(is.na(values) | (is.finite(values) & values >= 0 & values <= 1)),
                    "Quasibinomial regression requires distances between 0 and 1. Use a linear model for other distance measures."))
    }

    withProgress(message = "Fitting pairwise regression models", value = 0, {
      incProgress(0.15, detail = "Preparing distances and patient identifiers")
      result <- eval(regression_model_call(), envir = list(exp = exp))
      incProgress(0.85, detail = "Applying FDR correction")
      result
    })
  })

  cohort_regression_plot <- function() {
    results <- cohort_regression_results()
    validate(need(nrow(results) > 0, "No estimable pairwise regression results are available for these settings."))

    DIMPLE::plot_dist_regression_heatmap(results, p_val_col = "p.adj") +
      labs(
        title = if (identical(input$regression_outcome, "qdist"))
          paste("Quantile", input$regression_interval, "distance association with",
                input$regression_group_factor) else
          paste("Pairwise distance association with", input$regression_group_factor),
        subtitle = "Tile color shows the regression coefficient; significance stars use FDR-adjusted p-values."
      )
  }

  output$cohort_regression_heatmap <- renderPlot({
    cohort_regression_plot()
  })

  output$save_cohort_regression_heatmap <- downloadHandler(
    filename = "pairwise_distance_regression_heatmap.pdf",
    content = function(file) {
      ggsave(file, plot = cohort_regression_plot(), width = 9, height = 7)
    }
  )

  read_compute_file <- function(file_input) {
    req(file_input)
    ext <- tolower(tools::file_ext(file_input$name))

    if (identical(ext, "csv")) {
      return(utils::read.csv(file_input$datapath, check.names = FALSE))
    }
    if (identical(ext, "tsv")) {
      return(utils::read.delim(file_input$datapath, check.names = FALSE))
    }
    if (identical(ext, "xlsx")) {
      return(as.data.frame(readxl::read_excel(file_input$datapath)))
    }

    stop("Unsupported file type. Please upload CSV, TSV, or XLSX files.", call. = FALSE)
  }

  guess_compute_col <- function(col_names, pattern) {
    matches <- col_names[grepl(pattern, col_names, ignore.case = TRUE)]
    if (length(matches) > 0) matches[[1]] else ""
  }

  compute_cell_data <- reactive({
    req(input$compute_cell_file)
    read_compute_file(input$compute_cell_file)
  })

  compute_meta_data <- reactive({
    req(input$compute_meta_file)
    read_compute_file(input$compute_meta_file)
  })

  output$compute_col_roi_id_ui <- renderUI({
    req(compute_cell_data())
    cols <- names(compute_cell_data())
    selectInput(
      "compute_col_roi_id",
      "ROI / slide ID",
      choices = c("", cols),
      selected = guess_compute_col(cols, "image|roi|phenotype|core|slide")
    )
  })

  output$compute_col_x_ui <- renderUI({
    req(compute_cell_data())
    cols <- names(compute_cell_data())
    selectInput(
      "compute_col_x",
      "X coordinate",
      choices = c("", cols),
      selected = guess_compute_col(cols, "(^x$)|x.*coord|coord.*x")
    )
  })

  output$compute_col_y_ui <- renderUI({
    req(compute_cell_data())
    cols <- names(compute_cell_data())
    selectInput(
      "compute_col_y",
      "Y coordinate",
      choices = c("", cols),
      selected = guess_compute_col(cols, "(^y$)|y.*coord|coord.*y")
    )
  })

  output$compute_col_cell_type_ui <- renderUI({
    req(compute_cell_data())
    cols <- names(compute_cell_data())
    selectInput(
      "compute_col_cell_type",
      "Cell type",
      choices = c("", cols),
      selected = guess_compute_col(cols, "cell.*type|type|phenotype|marker|class")
    )
  })

  output$compute_col_meta_roi_id_ui <- renderUI({
    req(compute_meta_data())
    cols <- names(compute_meta_data())
    selectInput(
      "compute_col_meta_roi_id",
      "ROI / slide ID",
      choices = c("", cols),
      selected = guess_compute_col(cols, "image|roi|phenotype|core|slide")
    )
  })

  output$compute_col_patient_id_ui <- renderUI({
    req(compute_meta_data())
    cols <- names(compute_meta_data())
    selectInput(
      "compute_col_patient_id",
      "Patient / sample ID",
      choices = c("", cols),
      selected = guess_compute_col(cols, "patient|participant|subject|sample")
    )
  })

  output$distance_intensity_parameters <- renderUI({
    exp <- experiment()
    ps_default <- if (!is.null(exp) && !is.null(exp$ps)) exp$ps else 30
    bw_default <- if (!is.null(exp) && !is.null(exp$bw)) exp$bw else 40

    tagList(
      numericInput(
        "distance_ps",
        "Pixel size (ps)",
        value = ps_default,
        min = 1,
        step = 1
      ),
      numericInput(
        "distance_bw",
        "Smoothing bandwidth (bw)",
        value = bw_default,
        min = 1,
        step = 1
      )
    )
  })

  output$compute_mask_type_select <- renderUI({
    cell_types <- character(0)

    if (!is.null(input$compute_cell_file) &&
        !is.null(input$compute_col_cell_type) &&
        nzchar(input$compute_col_cell_type)) {
      cd <- compute_cell_data()
      cell_types <- sort(unique(as.character(cd[[input$compute_col_cell_type]])))
      cell_types <- cell_types[!is.na(cell_types) & nzchar(cell_types)]
    } else {
      exp <- experiment()
      if (!is.null(exp)) cell_types <- get_cell_types(exp)
    }

    req(length(cell_types) > 0)
    selectInput(
      "compute_mask_type",
      "Quantile mask cell type",
      choices = cell_types,
      selected = cell_types[[1]]
    )
  })

  compute_q_probs <- reactive({
    n <- as.integer(input$compute_n_bins)
    breaks <- round(seq(0, 100, length.out = n + 1))
    tibble::tibble(
      from = breaks[-(n + 1)],
      to = breaks[-1]
    )
  })

  output$distance_compute_status <- renderUI({
    exp <- experiment()

    if (is.null(exp)) {
      return(div(
        class = "notice",
        "No active experiment yet. Upload raw cell and metadata files here, or load an RDS experiment from the first tab."
      ))
    }

    details <- c(
      paste(format(length(exp), big.mark = ","), "slides"),
      if (!is.null(exp$ps) && !is.null(exp$bw)) paste0("ps ", exp$ps, ", bw ", exp$bw) else NULL,
      if (!is.null(exp$dist_metric_name)) paste("metric", exp$dist_metric_name) else "no pairwise distances"
    )

    div(
      class = "status-box",
      strong("Active experiment"),
      tags$br(),
      paste(details, collapse = " · ")
    )
  })

  clear_quantile_distances <- function(exp) {
    exp$mltplx_objects <- lapply(exp$mltplx_objects, function(obj) {
      obj$quantile_dist <- NULL
      obj
    })
    exp$qdist_mask <- NULL
    exp$qdist_n_quantiles <- NULL
    exp
  }

  observeEvent(input$compute_distances, {
    if (!full_app) {
      showNotification(
        "Spatial processing is disabled in this deployment. Run shiny_app(full_app = TRUE) locally to enable it.",
        type = "warning",
        duration = NULL
      )
      return()
    }

    req(input$distance_ps, input$distance_bw, input$distance_metric)

    result <- tryCatch({
      withProgress(
        message = "Processing DIMPLE experiment...",
        value = 0,
        {
          has_cell_upload <- !is.null(input$compute_cell_file)
          has_meta_upload <- !is.null(input$compute_meta_file)

          if (xor(has_cell_upload, has_meta_upload)) {
            stop("Upload both the cell data file and metadata file, or leave both blank to update the currently loaded experiment.", call. = FALSE)
          }

          if (has_cell_upload && has_meta_upload) {
            cd <- compute_cell_data()
            md <- compute_meta_data()

            required_inputs <- list(
              input$compute_col_roi_id,
              input$compute_col_x,
              input$compute_col_y,
              input$compute_col_cell_type,
              input$compute_col_meta_roi_id,
              input$compute_col_patient_id
            )
            missing_required <- vapply(
              required_inputs,
              function(x) is.null(x) || length(x) != 1 || !nzchar(x),
              logical(1)
            )
            if (any(missing_required)) {
              stop("Select all required cell-data and metadata columns before processing.", call. = FALSE)
            }
            if (identical(input$compute_col_meta_roi_id, input$compute_col_patient_id)) {
              stop("The metadata ROI/slide ID and patient/sample ID must be different columns.", call. = FALSE)
            }

            x <- suppressWarnings(as.numeric(cd[[input$compute_col_x]]))
            y <- suppressWarnings(as.numeric(cd[[input$compute_col_y]]))
            if (anyNA(x) || anyNA(y)) {
              stop("The selected X and Y coordinate columns must contain numeric, non-missing values.", call. = FALSE)
            }

            marks <- factor(cd[[input$compute_col_cell_type]])
            slide_id <- cd[[input$compute_col_roi_id]]
            if (anyNA(marks) || anyNA(slide_id)) {
              stop("Cell type and ROI/slide ID columns cannot contain missing values.", call. = FALSE)
            }

            metadata <- as.data.frame(md, check.names = FALSE)
            if (!identical(input$compute_col_meta_roi_id, "slide_id") && "slide_id" %in% names(metadata)) {
              stop("Metadata already contains a column named 'slide_id'. Select that column as the ROI/slide ID or rename it before upload.", call. = FALSE)
            }
            if (!identical(input$compute_col_patient_id, "patient_id") && "patient_id" %in% names(metadata)) {
              stop("Metadata already contains a column named 'patient_id'. Select that column as the patient/sample ID or rename it before upload.", call. = FALSE)
            }
            names(metadata)[match(input$compute_col_meta_roi_id, names(metadata))] <- "slide_id"
            names(metadata)[match(input$compute_col_patient_id, names(metadata))] <- "patient_id"
            metadata <- tibble::as_tibble(metadata)

            incProgress(0.35, detail = "Building experiment and estimating spatial intensities")
            exp <- DIMPLE::new_MltplxExperiment(
              x = x,
              y = y,
              marks = marks,
              slide_id = slide_id,
              ps = input$distance_ps,
              bw = input$distance_bw,
              metadata = metadata
            )
          } else {
            exp <- experiment()
            if (is.null(exp)) {
              stop("Load an experiment or upload both raw input files before processing.", call. = FALSE)
            }

            same_intensity_settings <- has_intensities(exp) &&
              isTRUE(all.equal(as.numeric(exp$ps), as.numeric(input$distance_ps))) &&
              isTRUE(all.equal(as.numeric(exp$bw), as.numeric(input$distance_bw)))

            if (!same_intensity_settings) {
              incProgress(0.35, detail = "Estimating spatial intensities")
              exp <- DIMPLE::update_intensity(
                exp,
                ps = input$distance_ps,
                bw = input$distance_bw
              )
            } else {
              incProgress(0.35, detail = "Using existing spatial intensities")
            }
          }

          incProgress(0.35, detail = "Computing pairwise distances")
          if (identical(input$distance_metric, "jsd")) {
            exp <- DIMPLE::update_dist(exp)
          } else if (identical(input$distance_metric, "cor")) {
            exp <- DIMPLE::update_dist(exp, cor)
          } else {
            stop("Unsupported distance metric.", call. = FALSE)
          }

          if (isTRUE(input$compute_quantile_distances)) {
            req(input$compute_n_bins, input$compute_mask_type)
            incProgress(0.25, detail = "Computing quantile-specific distances")
            if (identical(input$distance_metric, "jsd")) {
              exp <- DIMPLE::update_qdist(
                exp,
                jsd,
                input$compute_mask_type,
                compute_q_probs(),
                .dist_metric_name = "jsd"
              )
            } else {
              exp <- DIMPLE::update_qdist(
                exp,
                cor,
                input$compute_mask_type,
                compute_q_probs(),
                .dist_metric_name = "cor"
              )
            }
          } else {
            exp <- clear_quantile_distances(exp)
            incProgress(0.25, detail = "Skipping quantile-specific distances")
          }

          incProgress(0.05, detail = "Updating active experiment")
          exp
        }
      )
    }, error = function(e) {
      showNotification(
        paste("Unable to process experiment:", conditionMessage(e)),
        type = "error",
        duration = NULL
      )
      NULL
    })

    if (!is.null(result)) {
      experiment(result)
      showNotification(
        "Processing complete. The active experiment has been updated.",
        type = "message"
      )
    }
  })

  output$download_updated_experiment <- downloadHandler(
    filename = function() {
      paste0("DIMPLE_experiment_", format(Sys.Date(), "%Y%m%d"), ".RDS")
    },
    content = function(file) {
      validate(need(full_app, "Full processing/export is disabled in this deployment."))
      exp <- experiment()
      req(exp)
      saveRDS(exp, file)
    }
  )

  output$download_distances <- downloadHandler(
    filename = function() {
      paste0("DIMPLE_distances_", Sys.Date(), ".csv")
    },
    content = function(file) {
      validate(need(full_app, "Full processing/export is disabled in this deployment."))
      exp <- experiment()
      req(exp)
      validate(need(
        !is.null(exp$dist_metric_name),
        "No distance matrices are available."
      ))

      distances <- DIMPLE::dist_to_df(
        exp,
        reduce_symmetric = TRUE
      )

      utils::write.csv(distances, file, row.names = FALSE)
    }
  )

  output$quantile_notice <- renderUI({
    exp <- experiment()
    if (!has_quantile_dist(exp)) {
      div(
        class = "notice",
        "This slide does not contain quantile-specific distance information."
      )
    }
  })

  quantile_mask_plot <- function() {
    exp <- experiment()
    req(input$slide_ids_to_plot_mask)
    validate(need(has_quantile_dist(exp), "Quantile-specific distances are not available for this slide."))

    qdist1 <- filter_MltplxExp(exp, input$slide_ids_to_plot_mask)$mltplx_objects[[1]]$quantile_dist
    plot_quantile_intensity_surface(
      exp,
      qdist1$mask_type,
      cbind.data.frame(from = c(qdist1$quantiles[, 3]), to = c(qdist1$quantiles[, 4])),
      input$slide_ids_to_plot_mask
    )[[1]]
  }

  output$quantile_mask_plot <- renderPlot({
    quantile_mask_plot()
  })

  output$save_mask <- downloadHandler(
    filename = "quantile_mask.pdf",
    content = function(file) {
      ggsave(file, plot = quantile_mask_plot(), width = 8, height = 6)
    }
  )

  quantile_dm_plot <- function() {
    exp <- experiment()
    req(input$slide_ids_to_plot_mask)
    req(input$dm_plot_mode_qdist)
    validate(need(has_quantile_dist(exp), "Quantile-specific distances are not available for this slide."))

    eval(matrix_call(TRUE))
  }

  output$quantile_dm_plot <- renderPlot({
    quantile_dm_plot()
  })

  output$save_qdm <- downloadHandler(
    filename = "quantile_distance_matrix.pdf",
    content = function(file) {
      ggsave(file, plot = quantile_dm_plot(), width = 8, height = 6)
    }
  )

  url <- a(
    "DIMPLE on GitHub",
    href = "https://github.com/bayesrx/DIMPLE",
    target = "_blank",
    rel = "noopener noreferrer"
  )

  output$tab <- renderUI({
    tagList(url)
  })
}
