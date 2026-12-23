exp <- build_mltplx_exp(1200,seed=2025,n_slides=24)
exp <- add_mltplx_metadata(exp,n_patients=12)
exp <- update_intensity(exp,ps=2,bw=3)
exp <- update_dist(exp,cor)

test_that("Correct aggregation", {
  y <- unlist(lapply(exp$mltplx_objects, \(obj) obj$mltplx_dist$dist[1,2]))

  tb <- tibble(y=y,slide_id=exp$slide_ids) %>%
    left_join(exp$metadata,by="slide_id")

  # Without count adjustment, the group coefficient is the difference
  # between group means after aggregating each patient's slides.
  expected_difference <- function(agg_fun) {
    patient_data <- tb %>%
      group_by(patient_id, group) %>%
      summarise(y = agg_fun(y), .groups = "drop")
    mean(patient_data$y[patient_data$group == "G2"]) -
      mean(patient_data$y[patient_data$group == "G1"])
  }
  expected_val_max <- expected_difference(max)
  expected_val_min <- expected_difference(min)
  expected_val_median <- expected_difference(median)
  expected_val_mean <- expected_difference(mean)

  # Now with lm_dist function
  lm_dist_max <- lm_dist(exp, "group", agg_fun = max, adjust_counts = FALSE)
  lm_dist_min <- lm_dist(exp, "group", agg_fun = min, adjust_counts = FALSE)
  lm_dist_median <- lm_dist(exp, "group", agg_fun = median, adjust_counts = FALSE)
  lm_dist_mean <- lm_dist(exp, "group", agg_fun = mean, adjust_counts = FALSE)

  # Require estimates for every pair before checking numerical agreement.
  expect_equal(vapply(list(lm_dist_max, lm_dist_min, lm_dist_median, lm_dist_mean),
                      nrow, integer(1)), rep(3L, 4))

  # Results should agree up to ~ 8 decimal places.
  expect_true(abs(lm_dist_max$estimate[1] - expected_val_max) < 0.00000001)
  expect_true(abs(lm_dist_min$estimate[1] - expected_val_min) < 0.00000001)
  expect_true(abs(lm_dist_median$estimate[1] - expected_val_median) < 0.00000001)
  expect_true(abs(lm_dist_mean$estimate[1] - expected_val_mean) < 0.00000001)
})

test_that("lm_qdist works ", {
  set.seed(1234567)
  library(purrr)
  total_n_cells = 10000
  cell_x_values = runif(total_n_cells, 0, 600)
  cell_y_values = runif(total_n_cells, 0, 600)
  cell_marks = sample(c("Tumor", "Immune", "Other"), total_n_cells, replace = TRUE)
  slide_ids = rep(paste("Slide", 1:10), each = 1000)
  metadata = tibble(
    slide_id = paste("Slide", 1:10),
    patient_id = paste("Patient", 1:10),
    stage = sample(1:4, 10, replace = TRUE),
    age = sample(65:90, 10, replace = TRUE),
    group = rep(c("G1", "G2"), each = 5)
  )

  experiment = new_MltplxExperiment(x = cell_x_values,
                                    y = cell_y_values,
                                    marks = factor(cell_marks),
                                    slide_id = slide_ids,
                                    ps = 10, bw = 30,
                                    dist_metric = cor)

  #################################################
  # ERROR CATCHING

  # Check for error when metadata is absent
  expect_error(lm_qdist(experiment, "patient_id"),
               'Patient metadata must exist')

  experiment = update_metadata(experiment, metadata)

  # Nonexistant group factor
  expect_error(lm_qdist(experiment, "NONEXISTANT"),
               "Group factor must be in patient metadata")

  # No quantile dist
  expect_error(lm_qdist(experiment, "patient_id"),
               "Quantile dist must be created first")

  experiment = update_qdist(experiment,
                                cor,
                                "Tumor",
                                tibble(
                                  from = c(10, 50, 90),
                                  to   = c(20, 60, 100)
                                ))
  # Missing interval
  expect_error(lm_qdist(experiment,
                        "patient_id",
                        covariates = c("stage", "age")),
               'argument "interval" is missing, with no default')

  # interval not present
  expect_error(lm_qdist(experiment,
           "patient_id",
           interval = "20-30",
           covariates = c("stage", "age")),
           "Interval must be in q_probs")

  fit_1 <- lm_qdist(experiment,
                    "group",
                    interval = "50-60",
                    covariates = c("stage", "age"))

  expect_equal(nrow(fit_1), 3L)
  expect_true(all(is.finite(fit_1$estimate)))
  expect_true(all(is.finite(fit_1$p.value)))

  # Compare against independently fitted models for the selected interval,
  # including log-transformed cell counts and patient-clustered inference.
  reference_data <- qdist_to_df(experiment, reduce_symmetric = TRUE) %>%
    filter(interval == "50-60") %>%
    left_join(cell_type_counts(experiment), by = "slide_id")
  for (i in seq_len(nrow(fit_1))) {
    pair_data <- reference_data %>%
      filter(type1 == fit_1$type1[i], type2 == fit_1$type2[i])
    pair_data$count1 <- log1p(pair_data[[as.character(fit_1$type1[i])]])
    pair_data$count2 <- log1p(pair_data[[as.character(fit_1$type2[i])]])
    reference_fit <- lm(qdist ~ group + stage + age + count1 + count2,
                        data = pair_data)
    reference_vcov <- sandwich::vcovCL(reference_fit,
                                      cluster = pair_data$patient_id,
                                      type = "HC1")
    reference <- lmtest::coeftest(reference_fit, vcov = reference_vcov)
    expect_equal(fit_1$estimate[i], unname(reference["groupG2", "Estimate"]))
    expect_equal(fit_1$std.error[i], unname(reference["groupG2", "Std. Error"]))
    expect_equal(fit_1$p.value[i], unname(reference["groupG2", "Pr(>|t|)"]))
  }
  expect_equal(fit_1$p.adj, p.adjust(fit_1$p.value, method = "fdr"))

})

test_that("Adjust counts",{
  set.seed(2023)
  total_n_cells = 10000
  cell_x_values = runif(total_n_cells, 0, 600)
  cell_y_values = runif(total_n_cells, 0, 600)
  cell_marks = sample(c("Tumor", "Immune", "Other"), total_n_cells, replace = TRUE)
  slide_ids = rep(paste("Slide", 1:10), each = 1000)
  metadata = tibble(
    slide_id = paste("Slide", 1:10),
    patient_id = paste("Patient", 1:10),
    stage = sample(1:4, 10, replace = TRUE),
    age = sample(65:90, 10, replace = TRUE),
    group = sample(rep(c("G1","G2"),each = 5),replace = FALSE)
  )
  exp = new_MltplxExperiment(x = cell_x_values,
                            y = cell_y_values,
                            marks = factor(cell_marks),
                            slide_id = slide_ids,
                            ps = 10, bw = 30,
                            dist_metric = cor)
  exp <- update_metadata(exp,metadata)

  # check after adjusting for counts
  res1 <- lm_dist(exp,group_factor = "group",adjust_counts = TRUE)
  df <- dist_to_df(exp,reduce_symmetric = TRUE)
  ct_counts <- map_df(exp$mltplx_objects,\(mltplx_object) {
    table(mltplx_object$mltplx_image$ppp$marks)
  }) %>%
    mutate(slide_id = metadata$slide_id)
  df <- left_join(df,ct_counts,by="slide_id") %>%
    filter(type1 == "Immune",
           type2 == "Other") %>%
    group_by(patient_id,group,Immune,Other) %>%
    summarise(dist = median(dist)) %>%
    ungroup()
  expect_true(isTRUE(all.equal(unname(coef(lm(dist ~ group + log1p(Immune) + log1p(Other),data=df)))[2],
            res1 %>% filter(type1 == "Immune",type2 == "Other") %>% pull(estimate))))

  # check after NOT adjusting for counts
  res2 <- lm_dist(exp,group_factor = "group",adjust_counts = FALSE)
  df <- dist_to_df(exp,reduce_symmetric = TRUE)

  df <- df %>%
    filter(type1 == "Immune",
           type2 == "Other") %>%
    group_by(patient_id,group) %>%
    summarise(dist = median(dist)) %>%
    ungroup()
  expect_true(isTRUE(all.equal(unname(coef(lm(dist ~ group,data=df)))[2],
                               res2 %>% filter(type1 == "Immune",type2 == "Other") %>% pull(estimate))))

  expect_false(isTRUE(all.equal(unname(coef(lm(dist ~ group,data=df)))[2],
                               res1 %>% filter(type1 == "Immune",type2 == "Other") %>% pull(estimate))))
})

# test_that("agg_fun with no na.rm option is rejected", {
#   bad_fun <- function(x) sum(x)
#
#   expect_error(lm_dist(exp,"group",agg_fun = bad_fun),"na.rm must be an option in agg_fun")
# })
## TODO
## reduce_symmetric works correctly
## correct output structure (and computation) with and without covariates
## Covariates must be in metadata

