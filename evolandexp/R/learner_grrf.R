#' Guided Regularized Random Forest Learner
#'
#' The GRRF of Deng & Runger (2013, <https://doi.org/10.1016/j.patcog.2013.05.018>), registered as
#' `classif.grrf`, for selecting covariates with [mlr3filters::FilterImportance]. The gain of a
#' split on a feature that the forest has not used before is multiplied by the coefficient
#'
#' `(1 - gamma) * lambda + gamma * importance / max(importance)`,
#'
#' with the impurity importance from an ordinary random forest grown first. Both forests are
#' grown with [ranger::ranger()], the second with its `regularization.factor`. With `gamma = 0`
#' there is no first forest, and `lambda = 1` is then an ordinary random forest.
#'
#' @section Parameters:
#' - `gamma`: guidance, in \[0, 1\], default 0.5.
#' - `lambda`: base coefficient, in (0, 1\], default 1.
#' - `balance_classes`: weight the cases so that every class weighs the same; off by default.
#' - `num.threads`: default 1; the second forest always grows on one thread.
#' - The others are passed on to both forests, with the defaults of `ranger`.
#'
#' @section Model:
#' A list of `forest`, the second forest; `importance_initial`, the importance in the first one;
#' and `coef_reg`, the coefficient of each feature.
#'
#' @examples
#' learner <- mlr3::lrn("classif.grrf", gamma = 0.5, num.trees = 100L)
#' learner$train(mlr3::tsk("iris"))
#' learner$importance()
#' @export
LearnerClassifGrrf <- R6::R6Class(
  "LearnerClassifGrrf",
  inherit = mlr3::LearnerClassif,

  public = list(
    #' @description Create the learner.
    initialize = function() {
      ps <- paradox::ps(
        # guided regularization, Deng & Runger (2013)
        gamma = paradox::p_dbl(0, 1, default = 0.5, tags = "train"),
        lambda = paradox::p_dbl(0, 1, default = 1, tags = "train"),
        regularization.usedepth = paradox::p_lgl(default = FALSE, tags = "train"),
        # class-balanced case weights, n / (n_classes * n_class)
        balance_classes = paradox::p_lgl(default = FALSE, tags = "train"),
        # passed on to both ranger forests; defaults are ranger's, except num.threads
        num.trees = paradox::p_int(1L, default = 500L, tags = "train"),
        mtry = paradox::p_int(1L, tags = "train"),
        min.node.size = paradox::p_int(1L, tags = "train"),
        max.depth = paradox::p_int(0L, default = 0L, tags = "train"),
        sample.fraction = paradox::p_dbl(0, 1, tags = "train"),
        replace = paradox::p_lgl(default = TRUE, tags = "train"),
        splitrule = paradox::p_fct(
          c("gini", "extratrees", "hellinger"),
          default = "gini",
          tags = "train"
        ),
        num.random.splits = paradox::p_int(1L, default = 1L, tags = "train"),
        respect.unordered.factors = paradox::p_fct(
          c("ignore", "order", "partition"),
          tags = "train"
        ),
        num.threads = paradox::p_int(1L, default = 1L, tags = c("train", "predict")),
        seed = paradox::p_int(default = NULL, special_vals = list(NULL), tags = "train")
      )
      super$initialize(
        id = "classif.grrf",
        param_set = ps,
        predict_types = c("response", "prob"),
        feature_types = c("logical", "integer", "numeric", "factor", "ordered"),
        properties = c("twoclass", "multiclass", "importance"),
        packages = c("evolandexp", "ranger"),
        label = "Guided Regularized Random Forest",
        man = "evolandexp::LearnerClassifGrrf"
      )
    },

    #' @description Impurity importance of the features in the second forest, decreasing.
    #' Features the forest never split on score 0.
    importance = function() {
      stopifnot("No model stored; call $train() first" = !is.null(self$model))
      sort(self$model[["forest"]][["variable.importance"]], decreasing = TRUE)
    }
  ),

  private = list(
    .train = function(task) {
      # declared defaults fill unset parameters, so that what the parameter set documents is what
      # runs even after `$param_set$values <- list(...)` has dropped them
      pv <- utils::modifyList(
        self$param_set$default,
        self$param_set$get_values(tags = "train")
      )
      stopifnot("lambda must be greater than 0" = pv[["lambda"]] > 0)

      data <- task$data()
      y <- data[[task$target_names]]
      ranger_args <- c(
        list(
          x = data[, task$feature_names, with = FALSE],
          y = y,
          probability = self$predict_type == "prob",
          importance = "impurity"
        ),
        pv[setdiff(names(pv), c("gamma", "lambda", "balance_classes"))]
      )
      if (isTRUE(pv[["balance_classes"]])) {
        n_class <- table(y)
        ranger_args[["case.weights"]] <-
          as.numeric(length(y) / (length(n_class) * n_class[as.character(y)]))
      }

      # with gamma = 0 the coefficients do not depend on importance, so there is no first forest
      # and gamma = 0, lambda = 1 is a single, ordinary random forest
      importance_initial <- if (pv[["gamma"]] > 0) {
        do.call(ranger::ranger, ranger_args)[["variable.importance"]][task$feature_names]
      }
      coef_reg <-
        ((1 - pv[["gamma"]]) *
          pv[["lambda"]] +
          pv[["gamma"]] * normalize_importance(importance_initial)) |>
        rep_len(length(task$feature_names)) |>
        stats::setNames(task$feature_names)

      ranger_args[["regularization.factor"]] <- unname(coef_reg)
      list(
        forest = do.call(ranger::ranger, ranger_args),
        importance_initial = importance_initial,
        coef_reg = coef_reg
      )
    },

    .predict = function(task) {
      prediction <-
        stats::predict(
          self$model[["forest"]],
          data = task$data(cols = task$feature_names),
          num.threads = self$param_set$values[["num.threads"]] %||%
            self$param_set$default[["num.threads"]]
        )[["predictions"]]
      if (self$predict_type == "prob") {
        list(prob = prediction)
      } else {
        list(response = prediction)
      }
    }
  )
)

#' Importance relative to its maximum. A first forest without a single split carries no guidance:
#' all features count alike. Without a first forest, 0.
#' @noRd
normalize_importance <- function(importance) {
  if (is.null(importance)) {
    0
  } else if (max(importance) > 0) {
    importance / max(importance)
  } else {
    rep(1, length(importance))
  }
}
