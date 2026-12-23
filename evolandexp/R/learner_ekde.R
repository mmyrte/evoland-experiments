# SPDX-License-Identifier: GPL-3.0-or-later
# Derived from clumpy (GPL-3.0) by François-Rémi Mazy, see inst/COPYRIGHTS.

#' Bayes-eKDE Classification Learner
#'
#' Transition probabilities as `clumpy` estimates them (Mazy & Longaretti 2022,
#' <https://arxiv.org/abs/2203.17078>), registered as `classif.ekde`: Bayes' rule,
#' P(v|z) = P(v) rho(z|v) / rho(z), with a density of the features for each class v from
#' [ekde_fit()].
#'
#' The ratio is noisy where the densities are small, and its mean over the rows need not be the
#' prior P(v), so it is adjusted:
#'
#' - `adjustment = "ipf"` (default) multiplies each class by a factor, fitted at training by
#'   iterative proportional fitting, so that the mean probabilities over the training rows are
#'   the priors. rho(z) is the mixture of the class densities. The prediction of a row depends on
#'   that row only.
#' - `"none"` is the same without the factors.
#' - `"clumpy"` reproduces the reference (clumpy, `_bayes.py`): rho(z) is fitted on the rows to
#'   predict, and the adjustment is computed over them, so all cells have to be predicted
#'   together. Its rows sum to at most 1; `remainder_class` gets the difference.
#'
#' It takes numeric and integer features. A constant feature, or a class with no more rows than
#' features, cannot be whitened and is an error.
#'
#' @section Parameters:
#' - `bandwidth`, `h`, `q`, `whiten`, `boundary_correction`, `zero`, `num_threads`: see
#'   [ekde_fit()]. `kernel` can only be `"box"`.
#' - `bounds`, `lower`, `upper`: see [ekde_fit()]; one value, or one per feature, or a vector
#'   named by feature that leaves the others unbounded, or at the minimum or maximum of each
#'   class.
#' - `n_fit_max`: each density is fitted on a random subsample of at most this many rows.
#' - `adjustment`: see above. `n_corrections_max` limits its rounds, `tol` is the relative
#'   tolerance of `"ipf"`.
#' - `zero_density`: probabilities where every class density is 0, `"prior"` or `"uniform"`;
#'   not for `"clumpy"`.
#' - `remainder_class`: for `"clumpy"`; by default the negative class of a two-class task.
#'
#' @examples
#' task <- mlr3::tsk("iris")
#' learner <- mlr3::lrn("classif.ekde", predict_type = "prob", bounds = "left")
#' learner$train(task)
#' head(learner$predict(task)$prob)
#' @export
LearnerClassifEkde <- R6::R6Class(
  "LearnerClassifEkde",
  inherit = mlr3::LearnerClassif,

  public = list(
    #' @description Create the learner.
    initialize = function() {
      super$initialize(
        id = "classif.ekde",
        param_set = paradox::ps(
          # density estimator
          kernel = paradox::p_fct("box", default = "box", tags = "train"),
          bandwidth = paradox::p_fct(
            c("terrel", "scott", "silverman"),
            default = "terrel",
            tags = "train"
          ),
          h = paradox::p_dbl(0, default = NULL, special_vals = list(NULL), tags = "train"),
          q = paradox::p_int(1L, default = 51L, tags = "train"),
          whiten = paradox::p_lgl(default = TRUE, tags = "train"),
          bounds = paradox::p_uty(
            default = "none",
            tags = c("train", "predict"),
            custom_check = function(x) {
              if (is.character(x) && all(x %in% c("none", "left", "right", "both"))) {
                TRUE
              } else {
                "bounds must be a character vector of none, left, right, both"
              }
            }
          ),
          lower = paradox::p_uty(default = NULL, tags = c("train", "predict")),
          upper = paradox::p_uty(default = NULL, tags = c("train", "predict")),
          boundary_correction = paradox::p_fct(
            c("reference", "kernel", "none"),
            default = "reference",
            tags = c("train", "predict")
          ),
          zero = paradox::p_dbl(0, default = 1e-14, tags = c("train", "predict")),
          n_fit_max = paradox::p_int(1L, default = 100000L, tags = c("train", "predict")),
          # Bayes rule
          adjustment = paradox::p_fct(
            c("ipf", "clumpy", "none"),
            default = "ipf",
            tags = c("train", "predict")
          ),
          n_corrections_max = paradox::p_int(1L, default = 1000L, tags = c("train", "predict")),
          tol = paradox::p_dbl(0, default = 1e-10, tags = "train"),
          zero_density = paradox::p_fct(
            c("prior", "uniform"),
            default = "prior",
            tags = "predict"
          ),
          remainder_class = paradox::p_uty(default = NULL, tags = "predict"),
          num_threads = paradox::p_int(1L, default = 1L, tags = c("train", "predict"))
        ),
        predict_types = c("response", "prob"),
        feature_types = c("integer", "numeric"),
        properties = c("twoclass", "multiclass"),
        packages = "evolandexp",
        label = "Bayes-eKDE (Mazy & Longaretti)",
        man = "evolandexp::LearnerClassifEkde"
      )
    },

    #' @description Density of the features under the eKDE of each class, as fitted.
    #' @param newdata A data.frame with the features.
    #' @return A matrix, one column per class.
    densities = function(newdata) {
      stopifnot("No model stored; call $train() first" = !is.null(self$model))
      as.matrix(as.data.frame(newdata)[, self$model[["features"]], drop = FALSE]) |>
        private$.densities(self$model, private$.params()[["num_threads"]])
    }
  ),

  private = list(
    # declared defaults fill unset parameters, also after `$param_set$values <- list(...)`
    .params = function() {
      utils::modifyList(self$param_set$default, self$param_set$values)
    },

    .fit_density = function(X, params) {
      features <- colnames(X)
      ekde_fit(
        subsample_rows(X, params[["n_fit_max"]]),
        bandwidth = params[["bandwidth"]],
        h = params[["h"]],
        q = params[["q"]],
        whiten = params[["whiten"]],
        bounds = per_feature(params[["bounds"]], features, "none"),
        lower = per_feature(params[["lower"]], features, NA_real_),
        upper = per_feature(params[["upper"]], features, NA_real_),
        boundary_correction = params[["boundary_correction"]],
        zero = params[["zero"]]
      )
    },

    .densities = function(X, model, num_threads) {
      classes <- model[["classes"]]
      vapply(
        model[["kde"]][classes],
        function(kde) {
          if (is.null(kde)) numeric(nrow(X)) else ekde_predict(kde, X, num_threads)
        },
        numeric(nrow(X))
      ) |>
        matrix(nrow(X), length(classes), dimnames = list(NULL, classes))
    },

    .train = function(task) {
      params <- private$.params()
      X <- as_double_matrix(task$data(cols = task$feature_names))
      y <- task$truth()
      # sorted, so that the order of the task's rows does not even affect the rounding
      row_order <- order_rows(X, as.integer(y))
      X <- X[row_order, , drop = FALSE]
      y <- y[row_order]
      classes <- task$class_names

      fit_class <- function(class) {
        X_class <- X[y == class, , drop = FALSE]
        # a class without rows has density 0
        if (nrow(X_class) == 0L) {
          return(NULL)
        }
        tryCatch(
          private$.fit_density(X_class, params),
          error = function(e) {
            stop(
              glue::glue(
                "classif.ekde: class '{class}' ({nrow(X_class)} rows): {conditionMessage(e)}"
              ),
              call. = FALSE
            )
          }
        )
      }

      prior <- as.numeric(table(factor(y, levels = classes))) / length(y)
      model <- list(
        features = task$feature_names,
        classes = classes,
        prior = stats::setNames(prior, classes),
        kde = lapply(stats::setNames(nm = classes), fit_class),
        adjustment = params[["adjustment"]],
        factors = stats::setNames(rep(1, length(classes)), classes)
      )
      if (params[["adjustment"]] == "ipf") {
        model[["factors"]] <-
          private$.densities(X, model, params[["num_threads"]]) |>
          ipf_factors(model[["prior"]], params[["n_corrections_max"]], params[["tol"]])
      }
      model
    },

    .predict = function(task) {
      params <- private$.params()
      model <- self$model
      classes <- model[["classes"]]
      X <- as_double_matrix(task$data(cols = model[["features"]]))
      dens_v <- private$.densities(X, model, params[["num_threads"]])
      prob <- if (model[["adjustment"]] == "clumpy") {
        dens_v |>
          bayes_adjustment_clumpy(
            private$.fit_density(X, params) |> ekde_predict(X, params[["num_threads"]]),
            model[["prior"]],
            params[["n_corrections_max"]]
          ) |>
          fill_remainder(params[["remainder_class"]] %||% negative_class(task))
      } else {
        ipf_predict(dens_v, model[["prior"]], model[["factors"]], params[["zero_density"]])
      }
      if (self$predict_type == "prob") {
        list(prob = prob)
      } else {
        list(response = factor(classes[max.col(prob, ties.method = "first")], classes))
      }
    }
  )
)

#' A setting given as one value, one per feature or named by feature, as one value per feature
#' @noRd
per_feature <- function(x, features, fill) {
  filled <- stats::setNames(rep(fill, length(features)), features)
  if (is.null(x)) {
    return(filled)
  }
  if (!is.null(names(x))) {
    unknown <- setdiff(names(x), features)
    if (length(unknown) > 0L) {
      stop("classif.ekde: not a feature: ", toString(unknown), call. = FALSE)
    }
    filled[names(x)] <- x
    return(filled)
  }
  if (!length(x) %in% c(1L, length(features))) {
    stop("classif.ekde: give one value, or one per feature, or name the features", call. = FALSE)
  }
  stats::setNames(rep_len(x, length(features)), features)
}

#' At most `n_max` rows of `X`; which ones does not depend on their order, only on R's random
#' numbers
#' @noRd
subsample_rows <- function(X, n_max) {
  if (nrow(X) <= n_max) {
    return(X)
  }
  X <- X[order_rows(X), , drop = FALSE]
  X[sort(sample.int(nrow(X), n_max)), , drop = FALSE]
}

negative_class <- function(task) {
  if (length(task$class_names) != 2L) {
    stop(
      "classif.ekde: with adjustment = \"clumpy\" and more than two classes, set remainder_class",
      call. = FALSE
    )
  }
  task$negative
}

#' Give `class` one minus the probabilities of the others
#' @noRd
fill_remainder <- function(prob, class) {
  if (!class %in% colnames(prob)) {
    stop(glue::glue("classif.ekde: remainder_class is not a class: {class}"), call. = FALSE)
  }
  others <- setdiff(colnames(prob), class)
  prob[, class] <- pmax(0, 1 - rowSums(prob[, others, drop = FALSE]))
  prob
}
