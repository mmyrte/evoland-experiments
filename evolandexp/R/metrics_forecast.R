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

#' Scores of a Probabilistic Forecast
#'
#' `score_forecast()` scores the class frequencies of an ensemble, or a probability surface, by
#' `auc_scores()` and `brier_score()`.
#'
#' `auc_change` scores the probability of any change over the eligible cells; those of a class
#' that cannot change would only add certain negatives. `auc_transition` averages the AUC of each
#' transition within its initial class, weighted by its observed change. The Brier score is
#' multiclass (Brier 1950), and fair for an ensemble of `n_members` (Ferro 2014,
#' <https://doi.org/10.1002/qj.2270>).
#'
#' @inheritParams score_maps
#' @param p Numeric matrix of probabilities, cells x classes, whose rows sum to 1.
#' @param n_members Number of members if `p` holds the frequencies of an ensemble, for the fair
#'   correction of the Brier score.
#' @param p_change Numeric vector: probability of each cell to leave its initial class.
#' @param p_trans data.table of the probabilities that are not 0: index `i` of the cell, `final`
#'   class and `p`.
#' @return `score_forecast()` and `auc_scores()`: a data.table with one row. `brier_score()`: a
#'   number.
#' @export
score_forecast <- function(anterior, observed, p, viable, eligible, n_members = NA_integer_) {
  p_trans <-
    seq_len(ncol(p)) |>
    lapply(function(class) {
      i <- which(p[, class] > 0 & anterior != class)
      data.table(i = i, final = rep(class, length(i)), p = p[i, class])
    }) |>
    data.table::rbindlist()
  cbind(
    auc_scores(
      anterior,
      observed,
      p_change = 1 - p[cbind(seq_along(anterior), anterior)],
      p_trans,
      viable,
      eligible
    ),
    data.table(brier = brier_score(p, observed, eligible, n_members))
  )
}

#' @rdname score_forecast
#' @export
auc_scores <- function(anterior, observed, p_change, p_trans, viable, eligible) {
  transition_auc <- function(from, to) {
    index <- numeric(length(anterior))
    is_to <- which(p_trans[["final"]] == to)
    index[p_trans[["i"]][is_to]] <- p_trans[["p"]][is_to]
    in_from <- which(anterior == from)
    auc(index[in_from], observed[in_from] == to)
  }
  transitions <- viable[,
    .(
      auc = transition_auc(from, to),
      n_observed = sum(anterior == from & observed == to)
    ),
    by = .(from, to)
  ]
  data.table(
    auc_change = auc(p_change[eligible], (anterior != observed)[eligible]),
    auc_transition = transitions[!is.na(auc), sum(auc * n_observed) / sum(n_observed)]
  )
}

#' @rdname score_forecast
#' @export
brier_score <- function(p, observed, eligible, n_members = NA_integer_) {
  p <- p[eligible, , drop = FALSE]
  outcome <- matrix(0, nrow(p), ncol(p))
  outcome[cbind(seq_len(nrow(p)), observed[eligible])] <- 1
  score <- rowSums((p - outcome)^2)
  if (!is.na(n_members)) {
    score <- score - rowSums(p * (1 - p)) / (n_members - 1)
  }
  mean(score)
}

#' Class Frequencies of an Ensemble
#'
#' @param simulated Integer matrix of class codes with one column per member, or a list of
#'   vectors.
#' @param n_classes Largest class code.
#' @return Numeric matrix, cells x classes.
#' @export
class_frequencies <- function(simulated, n_classes) {
  if (is.list(simulated)) {
    simulated <- do.call(cbind, simulated)
  }
  vapply(seq_len(n_classes), \(class) rowMeans(simulated == class), numeric(nrow(simulated)))
}
