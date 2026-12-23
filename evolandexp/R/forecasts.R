#' Observed Rate of Each Transition
#'
#' `observed_transitions()` counts the transitions between two maps; the rate is the count over the
#' cells of the anterior class. `uniform_forecast()` gives every cell of a class these rates: it
#' knows the quantity of change, but not its location, and is the reference of the skill scores.
#'
#' @param cells data.table with one row per cell: `id_coord`, `anterior` and, for
#'   `observed_transitions()`, `observed` class.
#' @param rates data.table of `id_lulc_anterior`, `id_lulc_posterior` and `rate`.
#' @return `observed_transitions()`: a data.table of `id_lulc_anterior`, `id_lulc_posterior`,
#'   `count` and `rate`. `uniform_forecast()`: a data.table of `id_coord`, `class` and `p`.
#' @export
observed_transitions <- function(cells) {
  n_anterior <- cells[, .(n_anterior = .N), by = .(id_lulc_anterior = anterior)]
  cells[
    anterior != observed,
    .(count = .N),
    by = .(id_lulc_anterior = anterior, id_lulc_posterior = observed)
  ][
    n_anterior,
    on = "id_lulc_anterior",
    nomatch = NULL
  ][,
    .(id_lulc_anterior, id_lulc_posterior, count, rate = count / n_anterior)
  ]
}

#' @rdname observed_transitions
#' @export
uniform_forecast <- function(cells, rates) {
  cells[
    rates,
    on = c(anterior = "id_lulc_anterior"),
    allow.cartesian = TRUE,
    nomatch = NULL
  ][,
    .(id_coord, class = id_lulc_posterior, p = rate)
  ]
}

#' Transition Potentials as a Forecast
#'
#' `potentials_long()` replaces the transition of each potential with its posterior class.
#' `with_persistence()` adds the anterior class of each cell with the remaining probability.
#'
#' @param potentials data.table of `id_trans`, `id_coord` and `value`.
#' @param viable data.table of `id_trans`, `id_lulc_anterior` and `id_lulc_posterior`.
#' @param p_change data.table of `id_coord`, posterior `class` and `p`, without the persistence.
#' @param cells data.table with one row per cell, `id_coord` and `anterior` class.
#' @return A data.table of `id_coord`, `class` and `p`.
#' @export
potentials_long <- function(potentials, viable) {
  potentials[viable, on = "id_trans", nomatch = NULL][,
    .(id_coord, class = id_lulc_posterior, p = value)
  ]
}

#' @rdname potentials_long
#' @export
with_persistence <- function(p_change, cells) {
  persistence <-
    p_change[,
      .(p_leave = sum(p)),
      by = id_coord
    ][
      cells,
      on = "id_coord"
    ][,
      .(id_coord, class = anterior, p = 1 - data.table::fcoalesce(p_leave, 0))
    ]
  rbind(p_change[, .(id_coord, class, p)], persistence)
}

#' Score a Forecast Against the True Probabilities
#'
#' For a forecast p of an outcome drawn from the true probabilities q, the expected multiclass
#' Brier score is the distance to the truth, the sum of (p - q)^2 over the classes, plus an
#' irreducible term, the sum of q (1 - q).
#'
#' `scored_outcomes()` prepares the observed outcome and the true probability of every class in
#' every scored cell. `score_against_truth()` returns the Brier score of the observed outcome, the
#' distance to the truth and the expected score, averaged over the cells. All three are fair for an
#' ensemble of `n_members` (Ferro 2014, <https://doi.org/10.1002/qj.2270>).
#'
#' @param cells data.table with one row per cell: `id_coord`, `anterior` and `observed` class.
#' @param eligible `id_coord` of the cells to score.
#' @param truth data.table of the true transition probabilities: `id_coord`, `class`, `q`.
#' @param forecast data.table of `id_coord`, `class` and `p`; omitted classes have p = 0.
#' @param outcomes data.table returned by `scored_outcomes()`.
#' @param n_members Number of members if `forecast` holds the frequencies of an ensemble.
#' @return `scored_outcomes()`: a data.table of `id_coord`, `class`, outcome `o` (0 or 1) and `q`.
#'   `score_against_truth()`: a data.table with one row.
#' @export
scored_outcomes <- function(cells, eligible, truth) {
  scored <- cells[id_coord %in% eligible]
  outcomes <- CJ(id_coord = eligible, class = cells[, sort(unique(c(anterior, observed)))])
  outcomes[scored, on = .(id_coord, class = observed), o := 1]
  outcomes[
    with_persistence(truth[id_coord %in% eligible, .(id_coord, class, p = q)], scored),
    on = .(id_coord, class),
    q := i.p
  ]
  data.table::setnafill(outcomes, fill = 0, cols = c("o", "q"))[]
}

#' @rdname scored_outcomes
#' @export
score_against_truth <- function(forecast, outcomes, n_members = NA_integer_) {
  forecast[,
    .(p = sum(p)),
    by = .(id_coord, class)
  ][
    outcomes,
    on = .(id_coord, class)
  ][
    is.na(p),
    p := 0
  ][,
    .(
      realised = sum((p - o)^2),
      distance = sum((p - q)^2),
      irreducible = sum(q * (1 - q)),
      noise = if (is.na(n_members)) 0 else sum(p * (1 - p)) / (n_members - 1)
    ),
    by = id_coord
  ][,
    .(
      brier_realised = mean(realised - noise),
      distance_to_truth = mean(distance - noise),
      brier_expected = mean(distance - noise + irreducible)
    )
  ]
}

#' Probability of Every Class in Every Cell
#'
#' `probability_matrix()` arranges a forecast for `score_forecast()`, `class_probability_raster()`
#' for the allocators that read a suitability per class. Persistence takes what the transitions
#' leave of each cell's probability.
#'
#' @param p_change data.table of `id_coord`, posterior `class` and `p`, without the persistence.
#' @param cells data.table with one row per cell, `id_coord` and `anterior` class.
#' @param classes Class codes, 1 to n.
#' @param coords The `coords_minimal` table of an `evoland_db`.
#' @return `probability_matrix()`: a numeric matrix with a row per row of `cells` and a column per
#'   class. `class_probability_raster()`: a SpatRaster with a layer per class.
#' @export
probability_matrix <- function(p_change, cells, classes) {
  p <- matrix(0, nrow(cells), length(classes))
  row <- match(p_change[["id_coord"]], cells[["id_coord"]])
  is_change <- p_change[["class"]] != cells[["anterior"]][row]
  p[cbind(row, p_change[["class"]])[is_change, ]] <- p_change[["p"]][is_change]
  p[cbind(seq_len(nrow(cells)), cells[["anterior"]])] <- pmax(0, 1 - rowSums(p))
  p
}

#' @rdname probability_matrix
#' @export
class_probability_raster <- function(p_change, cells, classes, coords) {
  p <- probability_matrix(p_change, cells, classes)
  stopifnot("the probabilities of a cell must sum to 1" = all(abs(rowSums(p) - 1) < 1e-6))
  data.table(
    class = rep(classes, each = nrow(cells)),
    id_coord = rep(cells[["id_coord"]], times = length(classes)),
    value = as.vector(p)
  ) |>
    evoland.plus::as_ducklake_db_t(key_cols = c("class", "id_coord")) |>
    terra::rast(coords, value_col = "value")
}

#' Score Several Forecasts
#'
#' `score_forecasts()` applies `score_forecast()` to each forecast and adds the Brier skill against
#' the one named `reference`; `toc_curves()` returns their TOC curves for any change.
#'
#' @inheritParams score_forecast
#' @param forecasts Named list of probability matrices, cells x classes.
#' @param n_members Integer vector parallel to `forecasts`: the number of members of an ensemble,
#'   `NA` for other forecasts.
#' @param reference Name of the reference forecast.
#' @return A data.table with the name of the `forecast` in the first column.
#' @export
score_forecasts <- function(
  forecasts,
  n_members,
  anterior,
  observed,
  viable,
  eligible,
  reference = "uniform forecast"
) {
  Map(
    \(p, n) score_forecast(anterior, observed, p, viable, eligible, n),
    forecasts,
    n_members
  ) |>
    data.table::rbindlist(idcol = "forecast") |>
    _[, brier_skill := 1 - brier / brier[forecast == reference]][]
}

#' @rdname score_forecasts
#' @export
toc_curves <- function(forecasts, anterior, observed, eligible) {
  lapply(forecasts, function(p) {
    p_change <- 1 - p[cbind(seq_along(anterior), anterior)]
    toc_curve(p_change[eligible], (anterior != observed)[eligible])
  }) |>
    data.table::rbindlist(idcol = "forecast")
}
