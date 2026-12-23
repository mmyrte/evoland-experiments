#' @keywords internal
#' @importFrom data.table := .N .SD let data.table CJ
#' @importFrom Rcpp evalCpp
#' @useDynLib evolandexp, .registration = TRUE
"_PACKAGE"

utils::globalVariables(c(
  "V1",
  "a",
  "anterior",
  "b",
  "false_alarms",
  "final",
  "from",
  "hits",
  "misses",
  "n_observed",
  "p",
  "p_obs",
  "p_sim",
  "target",
  "threshold",
  "to",
  "w",
  "wrong_hits"
))

.onLoad <- function(libname, pkgname) {
  mlr3::mlr_learners$add("classif.grrf", LearnerClassifGrrf)
  mlr3::mlr_learners$add("classif.ekde", LearnerClassifEkde)
}
