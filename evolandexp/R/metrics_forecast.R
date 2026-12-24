#' Area under the Curve
#'
#' `auc()`: the area under the ROC curve, ties counted half (Mann-Whitney). It equals the area
#' of the Total Operating Characteristic (TOC; Pontius & Si 2014,
#' <https://doi.org/10.1080/13658816.2013.862623>) normalized by the area of its parallelogram.
#' `toc_curve()`: hits against hits + false alarms over all thresholds on the index.
#'
#' @param index Numeric vector: the larger, the more likely the cell is a target.
#' @param target Logical vector.
#' @param n_points Approximate number of points the curve is thinned to; the corners are kept.
#' @return `auc()`: a number, `NA` if all cells or none are targets. `toc_curve()`: a data.table
#'   of `hits_false_alarms`, `hits` and `threshold`.
#' @export
auc <- function(index, target) {
  target <- as.logical(target)
  n_targets <- sum(target)
  n_others <- length(target) - n_targets
  if (n_targets == 0 || n_others == 0) {
    return(NA_real_)
  }
  ranks <- data.table::frank(index, ties.method = "average")
  (sum(ranks[target]) - n_targets * (n_targets + 1) / 2) / (n_targets * n_others)
}

#' @rdname auc
#' @export
toc_curve <- function(index, target, n_points = 200L) {
  curve <-
    data.table(threshold = index, target = as.logical(target))[
      order(-threshold)
    ][,
      .(hits_false_alarms = seq_len(.N), hits = cumsum(target), threshold)
    ][
      # the last cell of each tied block
      c(threshold[-1] != threshold[-.N], TRUE)
    ]
  rbind(data.table(hits_false_alarms = 0, hits = 0, threshold = Inf), curve)[
    unique(c(1L, round(seq(1, .N, length.out = n_points)), .N))
  ]
}

#' AUC per Transition
#'
#' The AUC of each transition within its initial class, averaged with the observed change as weights.
#'
#' @inheritParams score_runs
#' @param p Matrix of the probability of each class, cells x classes.
#' @return A number.
#' @export
auc_transition <- function(anterior, observed, p, viable) {
  transition_auc <- function(from, to) {
    in_from <- which(anterior == from)
    auc(p[in_from, to], observed[in_from] == to)
  }
  viable[,
    .(
      auc = transition_auc(from, to),
      n_observed = sum(anterior == from & observed == to)
    ),
    by = .(from, to)
  ][
    !is.na(auc),
    sum(auc * n_observed) / sum(n_observed)
  ]
}

#' Scores of Probabilistic Forecasts
#'
#' `score_ensembles()` scores ensembles of runs with [evoland.plus::toc_auc_v()] and
#' [evoland.plus::brier_score_v()], whose fair version it returns. `score_forecasts()` computes the
#' same scores for forecasts that are not runs, such as potentials or the uniform forecast. Both
#' add the AUC per transition ([auc_transition()]) and score the AUC of any change and the
#' multiclass Brier score over the cells that can change. The Brier skill is relative to the
#' uniform forecast.
#'
#' `ensemble_frequencies()` returns the share of an ensemble's runs that put each cell in each class
#' ([evoland.plus::change_frequency_v()]). `toc_curves()` returns the TOC curves of forecasts for
#' any change.
#'
#' @inheritParams score_runs
#' @param ensembles Named list of integer vectors: the runs of each ensemble.
#' @param id_coord Identifiers of the cells, in the order of `anterior` and `observed`.
#' @param frequencies Named list of the `ensemble_frequencies()`, parallel to `ensembles`.
#' @param forecasts Named list of matrices of the probability of each class, cells x classes.
#' @param eligible Logical vector: the cells that can change.
#' @param reference Name of the reference forecast.
#' @return `ensemble_frequencies()`: a named list of matrices, cells x classes. The others: a
#'   data.table with the name of the `forecast` in the first column.
#' @export
score_ensembles <- function(
  db,
  ensembles,
  frequencies,
  id_run_reference,
  anterior,
  observed,
  viable,
  id_period_anterior = 2L,
  id_period_post = 3L
) {
  score <- function(view) {
    view(
      db,
      id_period_anterior = id_period_anterior,
      id_period_post = id_period_post,
      id_run_reference = id_run_reference,
      ensembles = ensembles
    )[
      names(ensembles),
      on = "ensemble"
    ]
  }
  brier <- score(evoland.plus::brier_score_v)
  data.table(
    forecast = names(ensembles),
    auc_change = score(evoland.plus::toc_auc_v)[["auc"]],
    auc_transition = vapply(
      frequencies[names(ensembles)],
      \(p) auc_transition(anterior, observed, p, viable),
      numeric(1)
    ),
    brier = brier[["brier_fair"]],
    brier_skill = brier[["skill_fair"]]
  )
}

#' @rdname score_ensembles
#' @export
ensemble_frequencies <- function(
  db,
  ensembles,
  id_run_reference,
  id_coord,
  n_classes,
  id_period_anterior = 2L,
  id_period_post = 3L
) {
  # one ensemble at a time, as a long table of all of them would not fit in memory
  lapply(ensembles, function(id_run) {
    vapply(
      seq_len(n_classes),
      function(class) {
        shares <- evoland.plus::change_frequency_v(
          db,
          id_period_anterior = id_period_anterior,
          id_period_post = id_period_post,
          id_run_reference = id_run_reference,
          ensembles = id_run,
          id_lulc_posterior = class
        )
        shares[["share"]][match(id_coord, shares[["id_coord"]])]
      },
      numeric(length(id_coord))
    )
  })
}

#' @rdname score_ensembles
#' @export
score_forecasts <- function(
  forecasts,
  anterior,
  observed,
  viable,
  eligible,
  reference = "uniform forecast"
) {
  lapply(forecasts, function(p) {
    data.table(
      auc_change = auc(p_change(p, anterior)[eligible], (anterior != observed)[eligible]),
      auc_transition = auc_transition(anterior, observed, p, viable),
      brier = mean(rowSums((p - outer(observed, seq_len(ncol(p)), "=="))^2)[eligible])
    )
  }) |>
    data.table::rbindlist(idcol = "forecast") |>
    _[, brier_skill := 1 - brier / brier[forecast == reference]][]
}

#' @rdname score_ensembles
#' @export
toc_curves <- function(forecasts, anterior, observed, eligible) {
  lapply(forecasts, function(p) {
    toc_curve(p_change(p, anterior)[eligible], (anterior != observed)[eligible])
  }) |>
    data.table::rbindlist(idcol = "forecast")
}

#' Probability of each cell to leave its initial class
#' @noRd
p_change <- function(p, anterior) {
  1 - p[cbind(seq_along(anterior), anterior)]
}
