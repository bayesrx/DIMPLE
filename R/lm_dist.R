#' Linear model of between-group differences in dist
#'
#' @param mltplx_experiment MltplxExperiment object
#' @param group_factor currently only supports binary group_factor. Must be a string for a column name in metadata.
#' @param agg_fun function to aggregate slide-level measurements to patient level. Must have option to remove NA rows via `na.rm = T`.
#' @param covariates vector of metadata columns to adjust for in linear model
#' @param slide_ids vector of slide_ids
#' @param types vector of types
#' @param adjust_counts whether or not to adjust for the total counts of each cell type in the linear model
#' @param method Use lm for patient-level aggregation of distances and counts, or lmer
#'   for slide-level data with a patient random intercept and Satterthwaite tests.
#' @param counts_transform Function applied to each count predictor after optional
#'   aggregation. Defaults to log1p. Use identity for raw counts.
#' @import dplyr
#' @return tibble containing all pairwise type comparisons between the groups in the grouping factor, along with inferential statistics
#' @export
lm_dist <- function(mltplx_experiment, group_factor, agg_fun = median, covariates = NULL,
                    slide_ids = NULL, types = NULL, adjust_counts = TRUE,
                    method = c("lm", "lmer"), counts_transform = log1p) {
  method <- match.arg(method)
  meta <- mltplx_experiment$metadata
  stopifnot("Patient metadata must exist" = !is.null(meta),
            "Group factor must be in patient metadata" = group_factor %in% names(meta),
            "Covariates must be in patient metadata" = all(covariates %in% names(meta)))
  if (method == "lmer" && !requireNamespace("lmerTest", quietly = TRUE))
    stop("Install lmerTest for mixed models with Satterthwaite p-values.")
  df <- dist_to_df(mltplx_experiment, reduce_symmetric = TRUE)
  if (!is.null(slide_ids)) df <- df[df$slide_id %in% slide_ids, ]
  if (!is.null(types)) df <- df[df$type1 %in% types | df$type2 %in% types, ]
  if (adjust_counts) counts <- cell_type_counts(mltplx_experiment)
  empty <- tibble::tibble(term = character(), estimate = numeric(), std.error = numeric(),
                          statistic = numeric(), p.value = numeric())
  if (!nrow(df)) return(dplyr::bind_cols(df[0, c("type1", "type2")], empty, p.adj = numeric()))

  result <- df %>% group_by(type1, type2) %>% group_modify(function(rows, pair) {
    # Keep count and model column names independent of arbitrary marker/metadata names.
    model <- data.frame(response = rows$dist, patient = rows$patient_id, group = rows[[group_factor]])
    cov_names <- if (length(covariates)) paste0("cov", seq_along(covariates)) else character()
    if (length(cov_names)) model[cov_names] <- rows[covariates]
    count_names <- character()
    if (adjust_counts) {
      idx <- match(rows$slide_id, counts$slide_id)
      for (marker in unique(as.character(c(pair$type1, pair$type2)))) {
        key <- paste0("count", length(count_names) + 1L)
        model[[key]] <- counts[[marker]][idx]
        count_names <- c(count_names, key)
      }
    }
    if (method == "lm") {
      model <- model %>% group_by(patient) %>%
        summarise(across(all_of(c("response", count_names)), ~ agg_fun(.x, na.rm = TRUE)),
                  across(all_of(c("group", cov_names)), first), .groups = "drop")
    }
    for (key in count_names) model[[key]] <- counts_transform(model[[key]])
    terms <- c("group", cov_names, count_names)
    if (method == "lmer") terms <- c(terms, "(1 | patient)")
    fm <- stats::reformulate(terms, response = "response")
    tryCatch({
      if (method == "lm") {
        fit <- stats::lm(fm, data = model)
        coefs <- broom::tidy(fit)
      } else {
        fit <- lmerTest::lmer(fm, data = model)
        tab <- coef(summary(fit))
        coefs <- tibble::tibble(term = rownames(tab), estimate = unname(tab[, "Estimate"]),
                                std.error = unname(tab[, "Std. Error"]), statistic = unname(tab[, "t value"]),
                                p.value = unname(tab[, "Pr(>|t|)"]))
      }
      coefs <- coefs[startsWith(coefs$term, "group"), ]
      coefs$term <- sub("^group", "", coefs$term)
      if (nrow(coefs)) coefs$term <- paste0(group_factor, coefs$term)
      coefs
    }, error = function(e) {
      warning(sprintf("Model for %s / %s: %s", pair$type1, pair$type2, conditionMessage(e)),
              call. = FALSE)
      empty
    })
  })
  result %>% ungroup() %>% mutate(p.adj = stats::p.adjust(p.value, method = "fdr"))
}

#' Linear model of between-group differences in quantile dist at specific quantile
#'
#' @param mltplx_experiment MltplxExperiment object
#' @param group_factor currently only supports binary group_factor. Must be a string for a column name in metadata.
#' @param interval string, which interval to condition on
#' @param agg_fun function to aggregate slide-level measurements to patient level. Must have option to remove NA rows via `na.rm = T`.
#' @param covariates vector of metadata columns to adjust for in linear model
#' @param slide_ids vector of slide_ids
#' @param types vector of types
#' @param adjust_counts whether or not to adjust for the total counts of each cell type in the linear model
#' @import dplyr
#' @return tibble containing all pairwise type comparisons between the groups in the grouping factor, along with inferential statistics
#' @export
lm_qdist <- function(mltplx_experiment,
                    group_factor,
                    interval,
                    agg_fun = median,
                    covariates = NULL,
                    slide_ids = NULL,
                    types = NULL,
                    adjust_counts = TRUE
) {
  stopifnot("Patient metadata must exist"=!is.null(mltplx_experiment$metadata))
  stopifnot("Group factor must be in patient metadata"=group_factor %in% colnames(mltplx_experiment$metadata))
  stopifnot("Quantile dist must be created first"=all(unlist(lapply(mltplx_experiment$mltplx_objects,\(obj) !is.null(obj$quantile_dist)))))


  df <- mltplx_experiment %>%
    qdist_to_df(reduce_symmetric = TRUE) %>%
    rename(intervals = interval)
  stopifnot("Interval must be in q_probs"=(interval %in% levels(df$intervals)))


  if(is.null(slide_ids)) slide_ids <- unique(df$slide_id)
  if(is.null(types)) types <- unique(df$type1)

  fm_string <- paste0("qdist ~ ", group_factor)
  if(!is.null(covariates)) fm_string <- paste0(fm_string, " + ",paste0(covariates,collapse = " + "))
  fm <- as.formula(fm_string)
  fm_immutable <- as.formula(fm_string)
  fm <- fm_immutable
  
  if(adjust_counts) {
    ct_counts <- cell_type_counts(mltplx_experiment)
    colnames(ct_counts) <- make.names(colnames(ct_counts))
    df <- df %>%
      left_join(ct_counts, by = "slide_id")
  }

  result <- df %>%
    filter(slide_id %in% slide_ids,
           intervals == interval,
           type1 %in% types | type2 %in% types) %>% # from reduce_symmetric
    group_by(patient_id,type1,type2) %>%
    mutate(.,qdist = agg_fun(qdist,na.rm = T)) %>%
    distinct(type1,type2,qdist,patient_id,.keep_all = T) %>%
    group_by(type1,type2) %>%
    group_modify(~{
      if(adjust_counts) {
        fm_string <- format(fm_immutable)
        fm_string <- paste0(fm_string," + ",make.names(.y$type1)," + ",make.names(.y$type2))
        fm <- as.formula(fm_string)
      }      
      tryCatch({
        lm(fm,data=.x)
      },error=\(e) {
        NULL
      }
      ) %>%
        broom::tidy()
    }) %>%
    ungroup() %>%
    filter(!stringr::str_detect(term,paste0(c("Intercept",covariates,make.names(levels(df$type1))),collapse = "|"))) %>%
    mutate(p.adj = p.adjust(p.value,method="fdr"))
  

  return(result)
}
