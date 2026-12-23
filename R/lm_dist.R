#' Linear model of between-group differences in dist
#'
#' Fits one of three main types of regression models to
#' (\code{DIMPLE}-generated) pairwise cell type-type distance
#' outcomes. Models are fitted to each pairwise distance separately;
#' the Benjamini Hochberg (1995) procedure is used to adjust for
#' multiple testing.
#'
#'
#' @param mltplx_experiment MltplxExperiment object.
#' @param group_factor currently only supports binary group_factor.
#'   Must be a string for a column name in metadata.
#' @param agg_fun function to aggregate slide-level measurements to
#'   patient level. Optional; ignored for mixed-effects models
#'   (see \code{method} below). Defaults to \code{NULL}/no
#'   aggregation.
#' @param covariates vector of metadata columns to adjust for in
#'   linear model.
#' @param slide_ids vector of slide_ids.
#' @param types vector of cell types.
#' @param adjust_counts whether or not to adjust for the total counts
#'   of each cell type in the linear model.
#' @param method one of \code{"lm"}, \code{"lmer"}, or
#'   \code{"quasibinomial"}. See Details.
#' @param counts_transform function applied to each count predictor
#'   after optional aggregation. Defaults to
#'   \code{\link[base]{log1p}}. Use identity (\code{\link[base]{I}})
#'   for raw counts.
#' @param robust_se use cluster-robust adjustments for standard errors
#'   in cases where there are multiple slides recorded per patient.
#'   Defaults to \code{TRUE}.
#' @param robust_se_type specify the type of robust standard error
#'   adjustment. Defaults to \code{"HC1"}; \code{"HC0"}, \code{"HC2"},
#'   or \code{"HC3"} may also be used (see
#'   \code{\link[sandwich]{vcovCL}} for details).
#' @param link name of link function used when
#'   \code{method = "quasibinomial"}. Defaults to \code{"logit"}.
#'
#' @details
#' Users specify the type of regression model via the \code{method}
#' argument. Broadly, \code{"lm"} and \code{"lmer"} (linear and linear
#' mixed-effects regression, respectively) are generally applicable
#' regardless of what measure has been used to generate the distance
#' outcomes. The third option, \code{"quasibinomial"}, is a more
#' specialized method, appropriate only when the distance measure is
#' constrained to take values in the unit interval (as with the
#' \code{DIMPLE} default, \code{\link{jsd}}).
#'
#' When the data contain multiple slides per patient, within-patient
#' distance outcomes are typically correlated. Typically, inferences
#' that do not account for this correlation may suffer from an
#' elevated false positive rate. \code{lm_dist} provides three main
#' ways to handle this situation.
#'
#' \enumerate{
#'   \item Use \code{method = "lm"} or \code{"quasibinomial"} with
#'     \code{robust_se = TRUE}. The latter flag tells \code{lm_dist}
#'     to use "cluster-robust, sandwich-type" estimates for standard
#'     errors (after MacKinnon and White, 1985).
#'
#'   \item Use \code{method = "lmer"}, which tells \code{lm_dist} to
#'     use linear mixed effects regression and include patient-level
#'     random intercepts.
#'
#'   \item Aggregate information across slides within patient prior to
#'     modeling, reducing the data to a one-"row"-per-patient type of
#'     format. Patient-level aggregation is more of a legacy option as
#'     it may lose power relative to the two options above, but can be
#'     useful in some situations. Provide a function value to the
#'     \code{agg_fun} argument, and use \code{method = "lm"} or
#'     \code{"quasibinomial"} to tell \code{lm_dist} to pre-aggregate
#'     the data. For example, to aggregate using median values, set,
#'     \code{agg_fun = \(x) median(x, na.rm = TRUE)}. Then, say a
#'     particular patient's data is associated with three slides and
#'     has slide-level distances equal to (0.1, 0.5, 0.6) for cell
#'     types A and B. For the A-B pair, these three slides would be
#'     reduced to the patient-level median, 0.5, prior to analyses.
#' }
#'
#' By default, all cell type-cell type distance models are adjusted
#' for slide-level counts of the respective component cell types.
#' Users may specify a function to transform the counts through the
#' \code{counts_transform} argument. Although we typically always
#' recommend cell type count adjustment, it can be suppressed by
#' setting \code{adjust_counts = FALSE}.
#'
#' @return tibble containing all pairwise type comparisons between the
#'   groups in the grouping factor, along with inferential statistics.
#'
#' @export
#' @import dplyr
#' @seealso \code{\link[lme4]{lmer}}, \code{\link[sandwich]{vcovCL}},
#'   \code{\link[stats]{glm}}
#'
#' @references
#' Benjamini Y and Hochberg Y (1995) Controlling the false discovery rate: A Practical and powerful approach to multiple testing. JRSSB 57(1):289–300. \doi{10.1111/j.2517-6161.1995.tb02031.x}.
#'
#' MacKinnon JG, White H (1985) Some heteroskedasticity-consistent covariance matrix estimators with improved finite sample properties. J Econom 29(3):305–325. \doi{10.1016/0304-4076(85)90158-7}.
#'
#'
lm_dist <- function(
  mltplx_experiment,
  group_factor,
  method = c("lm", "lmer", "quasibinomial"),
  agg_fun = NULL,          # Ignored for mixed-effects models
  covariates = NULL,
  slide_ids = NULL,
  types = NULL,
  adjust_counts = TRUE,
  counts_transform = log1p,
  robust_se = TRUE,
  robust_se_type = "HC1",
  link = "logit"           # Used for quasibinomial models
) {
  method <- match.arg(method)
  meta <- mltplx_experiment$metadata
  stopifnot(
    "Patient metadata must exist" = !is.null(meta),
    "Group factor must be in patient metadata" =
      group_factor %in% names(meta),
    "Covariates must be in patient metadata" =
      all(covariates %in% names(meta))
  )
  if ( method == "lmer" &&
        !requireNamespace("lmerTest", quietly = TRUE) )
    stop("Install lmerTest for mixed models with Satterthwaite ",
         "p-values.")
  df <- dist_to_df(mltplx_experiment, reduce_symmetric = TRUE)
  if ( !is.null(slide_ids) )
    df <- df[df$slide_id %in% slide_ids, ]
  if ( !is.null(types) )
    df <- df[df$type1 %in% types | df$type2 %in% types, ]
  if ( adjust_counts )
    counts <- cell_type_counts(mltplx_experiment)
  empty <- tibble::tibble(
    term = character(), estimate = numeric(), std.error = numeric(),
    statistic = numeric(), p.value = numeric()
  )
  if ( !nrow(df) )  # If data are empty, return empty result
    return(dplyr::bind_cols(
      df[0, c("type1", "type2")], empty,p.adj = numeric())
    )
  ##
  is_glm <- method %in% c("lm", "quasibinomial")
  get_vcov <- function( model, data, robust = TRUE, type = "HC1" ) {
    if ( inherits(model, c("lmerMod", "glmerMod")) || !robust ) {
      vcov( model )
    } else {
      drop <- na.action( model )
      clus <- if ( is.null(drop) ) data$patient
      else data$patient[-drop]
      sandwich::vcovCL( model, clus, type )
    }
  }
  result <- group_by(df, type1, type2) %>%
    group_modify(
      function(rows, pair) {
        ## Keep count and model column names independent of arbitrary
        ## marker/metadata names.
        model <- data.frame(
          response = rows$dist,
          patient = rows$patient_id,
          group = rows[[group_factor]]
        )
        cov_names <- if (length(covariates))
                       paste0("cov", seq_along(covariates))
        else character()
        if (length(cov_names)) model[cov_names] <- rows[covariates]
        count_names <- character()
        if ( adjust_counts ) {
          idx <- match(rows$slide_id, counts$slide_id)
          u_types <- unique(as.character(c(pair$type1, pair$type2)))
          stopifnot(all(u_types %in% names(counts)))
          for ( marker in u_types ) {
            key <- paste0("count", length(count_names) + 1L)
            model[[key]] <- counts[[marker]][idx]
            count_names <- c(count_names, key)
          }
        }
        if ( is_glm && !is.null(agg_fun) ) {
          ## Aggregate slide data for each patient
          model <- group_by(model, patient) %>%
            summarize(
              across( all_of(c("response", count_names)), agg_fun ),
              across( all_of(c("group", cov_names)), dplyr::first ),
              .groups = "drop"
            )
        }
        for ( key in count_names )
          model[[key]] <- counts_transform(model[[key]])
        terms <- c("group", cov_names, count_names)
        if ( method == "lmer" )
          terms <- c(terms, "(1 | patient)")
        fm <- stats::reformulate(terms, response = "response")
        tryCatch({
          if ( is_glm ) {
            if ( method == "lm" )
              fit <- stats::lm(fm, data = model)
            else if ( method == "quasibinomial" )
              fit <- stats::glm(
                fm, data = model, family = quasibinomial(link = link)
              )
            if ( anyNA(coef(fit)) )
              stop( "Model is rank-deficient." )
            V <- get_vcov(fit, model, robust_se, robust_se_type)
            coefs <- broom::tidy(lmtest::coeftest(fit, vcov = V))
          } else {
            fit <- lmerTest::lmer(fm, data = model)
            if ( lme4::isSingular(fit) )
              stop( "Model is rank-deficient." )
            tab <- coef(summary(fit))
            coefs <- tibble::tibble(
              term = rownames(tab),
              estimate = unname(tab[, "Estimate"]),
              std.error = unname(tab[, "Std. Error"]),
              statistic = unname(tab[, "t value"]),
              p.value = unname(tab[, "Pr(>|t|)"]))
          }
          coefs <- coefs[startsWith(coefs$term, "group"), ]
          coefs$term <- sub("^group", "", coefs$term)
          if ( nrow(coefs) )
            coefs$term <- paste0(group_factor, coefs$term)
          coefs
        },
        error = function(e) {
          warning(
            sprintf(
              "Model for %s / %s: %s", pair$type1, pair$type2,
              conditionMessage(e)
            ),
            call. = FALSE
          )
          empty
        })
      })
  result <- ungroup(result) %>%
    mutate(p.adj = stats::p.adjust(p.value, method = "fdr"))
  attr(result, "method") <- method
  attr(result, "agg_fun") <- if ( method == "lmer" ) NULL else agg_fun
  attr(result, "robust_se") <- ifelse( is_glm, robust_se, FALSE )
  result
}

#' Linear model of between-group differences in quantile dist at specific quantile
#'
#' Fits one of three main types of regression models to
#' (\code{DIMPLE}-generated) pairwise cell type-type quantile distance
#' outcomes. Models are fitted to each pairwise distance separately;
#' the Benjamini Hochberg (1995) procedure is used to adjust for
#' multiple testing.
#'
#'
#' @param mltplx_experiment MltplxExperiment object.
#' @param group_factor currently only supports binary group_factor.
#'   Must be a string for a column name in metadata.
#' @param interval string, which interval to condition on.
#' @param agg_fun function to aggregate slide-level measurements to
#'   patient level. Optional; ignored for mixed-effects models
#'   (see \code{method} below). Defaults to \code{NULL}/no
#'   aggregation.
#' @param covariates vector of metadata columns to adjust for in
#'   linear model.
#' @param slide_ids vector of slide_ids.
#' @param types vector of cell types.
#' @param adjust_counts whether or not to adjust for the total counts
#'   of each cell type in the linear model.
#' @param method one of \code{"lm"}, \code{"lmer"}, or
#'   \code{"quasibinomial"}. See Details.
#' @param counts_transform function applied to each count predictor
#'   after optional aggregation. Defaults to
#'   \code{\link[base]{log1p}}. Use identity (\code{\link[base]{I}})
#'   for raw counts.
#' @param robust_se use cluster-robust adjustments for standard errors
#'   in cases where there are multiple slides recorded per patient.
#'   Defaults to \code{TRUE}.
#' @param robust_se_type specify the type of robust standard error
#'   adjustment. Defaults to \code{"HC1"}; \code{"HC0"}, \code{"HC2"},
#'   or \code{"HC3"} may also be used (see
#'   \code{\link[sandwich]{vcovCL}} for details).
#' @param link name of link function used when
#'   \code{method = "quasibinomial"}. Defaults to \code{"logit"}.
#'
#' @details
#' Users specify the type of regression model via the \code{method}
#' argument. Broadly, \code{"lm"} and \code{"lmer"} (linear and linear
#' mixed-effects regression, respectively) are generally applicable
#' regardless of what measure has been used to generate the distance
#' outcomes. The third option, \code{"quasibinomial"}, is a more
#' specialized method, appropriate only when the distance measure is
#' constrained to take values in the unit interval (as with the
#' \code{DIMPLE} default, \code{\link{jsd}}).
#'
#' When the data contain multiple slides per patient, within-patient
#' distance outcomes are typically correlated. Typically, inferences
#' that do not account for this correlation may suffer from an
#' elevated false positive rate. \code{lm_qdist} provides three main
#' ways to handle this situation.
#'
#' \enumerate{
#'   \item Use \code{method = "lm"} or \code{"quasibinomial"} with
#'     \code{robust_se = TRUE}. The latter flag tells \code{lm_qdist}
#'     to use "cluster-robust, sandwich-type" estimates for standard
#'     errors (after MacKinnon and White, 1985).
#'
#'   \item Use \code{method = "lmer"}, which tells \code{lm_qdist} to
#'     use linear mixed effects regression and include patient-level
#'     random intercepts.
#'
#'   \item Aggregate information across slides within patient prior to
#'     modeling, reducing the data to a one-"row"-per-patient type of
#'     format. Patient-level aggregation is more of a legacy option as
#'     it may lose power relative to the two options above, but can be
#'     useful in some situations. Provide a function value to the
#'     \code{agg_fun} argument, and use \code{method = "lm"} or
#'     \code{"quasibinomial"} to tell \code{lm_qdist} to pre-aggregate
#'     the data. For example, to aggregate using median values, set,
#'     \code{agg_fun = \(x) median(x, na.rm = TRUE)}. Then, say a
#'     particular patient's data is associated with three slides and
#'     has slide-level distances equal to (0.1, 0.5, 0.6) for cell
#'     types A and B. For the A-B pair, these three slides would be
#'     reduced to the patient-level median, 0.5, prior to analyses.
#' }
#'
#' By default, all cell type-cell type distance models are adjusted
#' for slide-level counts of the respective component cell types.
#' Users may specify a function to transform the counts through the
#' \code{counts_transform} argument. Although we typically always
#' recommend cell type count adjustment, it can be suppressed by
#' setting \code{adjust_counts = FALSE}.
#'
#' @return tibble containing all pairwise type comparisons between the
#'   groups in the grouping factor, along with inferential statistics.
#'
#' @export
#' @import dplyr
#' @seealso \code{\link[lme4]{lmer}}, \code{\link[sandwich]{vcovCL}},
#'   \code{\link[stats]{glm}}
#'
#' @references
#' Benjamini Y and Hochberg Y (1995) Controlling the false discovery rate: A Practical and powerful approach to multiple testing. JRSSB 57(1):289–300. \doi{10.1111/j.2517-6161.1995.tb02031.x}.
#'
#' MacKinnon JG, White H (1985) Some heteroskedasticity-consistent covariance matrix estimators with improved finite sample properties. J Econom 29(3):305–325. \doi{10.1016/0304-4076(85)90158-7}.
#'
#'
lm_qdist <- function(
  mltplx_experiment,
  group_factor,
  interval,
  method = c("lm", "lmer", "quasibinomial"),
  agg_fun = NULL,          # Ignored for mixed-effects models
  covariates = NULL,
  slide_ids = NULL,
  types = NULL,
  adjust_counts = TRUE,
  counts_transform = log1p,
  robust_se = TRUE,
  robust_se_type = "HC1",
  link = "logit"           # Used for quasibinomial models
) {
  method <- match.arg(method)
  meta <- mltplx_experiment$metadata
  stopifnot(
    "Patient metadata must exist" = !is.null(meta),
    "Group factor must be in patient metadata" =
      group_factor %in% names(meta),
    "Covariates must be in patient metadata" =
      all(covariates %in% names(meta))
  )
  if ( method == "lmer" &&
        !requireNamespace("lmerTest", quietly = TRUE) )
    stop("Install lmerTest for mixed models with Satterthwaite ",
         "p-values.")
  stopifnot("Quantile dist must be created first" = all(unlist(lapply(
    mltplx_experiment$mltplx_objects,
    function(obj) !is.null(obj$quantile_dist)
  ))))
  df <- qdist_to_df(mltplx_experiment, reduce_symmetric = TRUE)
  stopifnot("Interval must be in q_probs" = interval %in% levels(df$interval))
  df <- df[df$interval == interval, ]
  if ( !is.null(slide_ids) )
    df <- df[df$slide_id %in% slide_ids, ]
  if ( !is.null(types) )
    df <- df[df$type1 %in% types | df$type2 %in% types, ]
  if ( adjust_counts )
    counts <- cell_type_counts(mltplx_experiment)
  empty <- tibble::tibble(
    term = character(), estimate = numeric(), std.error = numeric(),
    statistic = numeric(), p.value = numeric()
  )
  if ( !nrow(df) )  # If data are empty, return empty result
    return(dplyr::bind_cols(
      df[0, c("type1", "type2")], empty,p.adj = numeric())
    )
  ##
  is_glm <- method %in% c("lm", "quasibinomial")
  get_vcov <- function( model, data, robust = TRUE, type = "HC1" ) {
    if ( inherits(model, c("lmerMod", "glmerMod")) || !robust ) {
      vcov( model )
    } else {
      drop <- na.action( model )
      clus <- if ( is.null(drop) ) data$patient
      else data$patient[-drop]
      sandwich::vcovCL( model, clus, type )
    }
  }
  result <- group_by(df, type1, type2) %>%
    group_modify(
      function(rows, pair) {
        ## Keep count and model column names independent of arbitrary
        ## marker/metadata names.
        model <- data.frame(
          response = rows$qdist,
          patient = rows$patient_id,
          group = rows[[group_factor]]
        )
        cov_names <- if (length(covariates))
                       paste0("cov", seq_along(covariates))
        else character()
        if (length(cov_names)) model[cov_names] <- rows[covariates]
        count_names <- character()
        if ( adjust_counts ) {
          idx <- match(rows$slide_id, counts$slide_id)
          u_types <- unique(as.character(c(pair$type1, pair$type2)))
          stopifnot(all(u_types %in% names(counts)))
          for ( marker in u_types ) {
            key <- paste0("count", length(count_names) + 1L)
            model[[key]] <- counts[[marker]][idx]
            count_names <- c(count_names, key)
          }
        }
        if ( is_glm && !is.null(agg_fun) ) {
          ## Aggregate slide data for each patient
          model <- group_by(model, patient) %>%
            summarize(
              across( all_of(c("response", count_names)), agg_fun ),
              across( all_of(c("group", cov_names)), dplyr::first ),
              .groups = "drop"
            )
        }
        for ( key in count_names )
          model[[key]] <- counts_transform(model[[key]])
        terms <- c("group", cov_names, count_names)
        if ( method == "lmer" )
          terms <- c(terms, "(1 | patient)")
        fm <- stats::reformulate(terms, response = "response")
        tryCatch({
          if ( is_glm ) {
            if ( method == "lm" )
              fit <- stats::lm(fm, data = model)
            else if ( method == "quasibinomial" )
              fit <- stats::glm(
                fm, data = model, family = quasibinomial(link = link)
              )
            if ( anyNA(coef(fit)) )
              stop( "Model is rank-deficient." )
            V <- get_vcov(fit, model, robust_se, robust_se_type)
            coefs <- broom::tidy(lmtest::coeftest(fit, vcov = V))
          } else {
            fit <- lmerTest::lmer(fm, data = model)
            if ( lme4::isSingular(fit) )
              stop( "Model is rank-deficient." )
            tab <- coef(summary(fit))
            coefs <- tibble::tibble(
              term = rownames(tab),
              estimate = unname(tab[, "Estimate"]),
              std.error = unname(tab[, "Std. Error"]),
              statistic = unname(tab[, "t value"]),
              p.value = unname(tab[, "Pr(>|t|)"]))
          }
          coefs <- coefs[startsWith(coefs$term, "group"), ]
          coefs$term <- sub("^group", "", coefs$term)
          if ( nrow(coefs) )
            coefs$term <- paste0(group_factor, coefs$term)
          coefs
        },
        error = function(e) {
          warning(
            sprintf(
              "Model for %s / %s: %s", pair$type1, pair$type2,
              conditionMessage(e)
            ),
            call. = FALSE
          )
          empty
        })
      })
  result <- ungroup(result) %>%
    mutate(p.adj = stats::p.adjust(p.value, method = "fdr"))
  attr(result, "method") <- method
  attr(result, "agg_fun") <- if ( method == "lmer" ) NULL else agg_fun
  attr(result, "robust_se") <- ifelse( is_glm, robust_se, FALSE )
  result
}

