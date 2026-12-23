# Namespace imports for functions used without qualification.
#' @importFrom stats coef na.action na.omit p.adjust quantile quasibinomial rpois runif setNames vcov
#' @importFrom utils combn
NULL

# Column names evaluated in dplyr data masks and ggplot2 aesthetic mappings.
utils::globalVariables(c(
  ".",
  ".cohort_group",
  ".env",
  "Cell Type",
  "Freq",
  "Var1",
  "Var2",
  "Var3",
  "X",
  "Y",
  "cell_label",
  "dist",
  "estimate",
  "family",
  "gp",
  "gp_bin",
  "intensity",
  "interval",
  "node_size",
  "p.value",
  "p1",
  "p1_p2",
  "p2",
  "patient",
  "patient_id",
  "q1",
  "q2",
  "q_fac",
  "q_fac_for_plot",
  "qdist",
  "r",
  "slide_id",
  "strength",
  "type",
  "type1",
  "type2",
  "val",
  "x",
  "x1",
  "x2",
  "y"
))
