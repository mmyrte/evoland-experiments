#' Where Change Is Placed
#'
#' Tests whether change follows the probabilities it should have been drawn from.
#' `transition_percentiles()` ranks each cell's probability among the cells that could make the
#' same transition. `mass_cdf()` is the distribution of the percentiles of an unbiased draw: the
#' share of the probability mass up to each percentile. `ks_distance()` is the Kolmogorov-Smirnov
#' distance between a sample of percentiles and that distribution. `simulated_p_value()` compares a
#' distance with distances simulated under the null hypothesis, since the tabulated p-values assume
#' a continuous distribution and a fixed number of draws.
#'
#' @param prob data.table with one row per cell and transition it can make: `anterior` and
#'   posterior `class`, and the probability `p`. Other columns are kept.
#' @param by Names of the columns that identify a transition.
#' @param percentile Numeric vector of percentiles in \[0, 1\].
#' @param weight Numeric vector parallel to `percentile`: the probability mass.
#' @param cdf data.table returned by `mass_cdf()`.
#' @param d Numeric vector of distances.
#' @param d_null Numeric vector of distances simulated under the null hypothesis.
#' @return `transition_percentiles()`: a copy of `prob` with the column `percentile`. `mass_cdf()`:
#'   a data.table of `percentile` and `cdf`. The others: a numeric vector.
#' @export
transition_percentiles <- function(prob, by = c("anterior", "class")) {
  data.table::copy(prob)[,
    percentile := data.table::frank(p, ties.method = "average") / .N,
    by = by
  ][]
}

#' @rdname transition_percentiles
#' @export
mass_cdf <- function(percentile, weight) {
  data.table(percentile, weight)[,
    .(mass = sum(weight)),
    keyby = percentile
  ][,
    .(percentile, cdf = cumsum(mass) / sum(mass))
  ]
}

#' @rdname transition_percentiles
#' @export
ks_distance <- function(percentile, cdf) {
  if (length(percentile) == 0L) {
    return(NA_real_)
  }
  # both are step functions that jump only at the percentiles of `cdf`, so the largest distance
  # is found there
  empirical <- findInterval(cdf[["percentile"]], sort(percentile)) / length(percentile)
  max(abs(empirical - cdf[["cdf"]]))
}

#' @rdname transition_percentiles
#' @export
simulated_p_value <- function(d, d_null) {
  vapply(d, \(x) (1 + sum(d_null >= x)) / (1 + length(d_null)), numeric(1))
}
