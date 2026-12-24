#' @keywords internal
#' @importFrom data.table := .N .SD let data.table CJ
#' @importFrom Rcpp evalCpp
#' @useDynLib evolandexp, .registration = TRUE
"_PACKAGE"

utils::globalVariables(c(
  "V1",
  ".",
  "a",
  "anterior",
  "auc_change",
  "b",
  "brier",
  "brier_skill",
  "cell",
  "count",
  "distance",
  "ensemble",
  "false_alarms",
  "final",
  "forecast",
  "from",
  "hits",
  "i.brier",
  "i.p",
  "id_coord",
  "id_lulc_anterior",
  "id_lulc_posterior",
  "id_period",
  "id_run",
  "id_trans",
  "irreducible",
  "is_extrapolated",
  "is_viable",
  "lat",
  "layer",
  "lon",
  "lower",
  "mass",
  "misses",
  "n_observed",
  "noise",
  "o",
  "observed",
  "p",
  "p_leave",
  "p_obs",
  "p_sim",
  "path",
  "percentile",
  "probability",
  "q",
  "rate",
  "share",
  "similarity",
  "realised",
  "target",
  "threshold",
  "to",
  "value",
  "w",
  "wrong_hits"
))

.onLoad <- function(libname, pkgname) {
  mlr3::mlr_learners$add("classif.grrf", LearnerClassifGrrf)
  mlr3::mlr_learners$add("classif.ekde", LearnerClassifEkde)
}
