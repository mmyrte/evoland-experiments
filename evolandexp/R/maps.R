#' Simulated Maps
#'
#' The result files store simulated maps sparsely, as the cells whose class differs from the
#' anterior map. `simulated_map()` restores one of them. `read_lulc_maps()` reads maps written by a
#' tool outside `evoland.plus`, by cell index instead of point geometries, which takes a fraction
#' of the time.
#'
#' @param run `id_run` of the map.
#' @param changes data.table of `id_run`, `id_coord` and `simulated` class.
#' @param cells data.table with one row per cell, `id_coord` and `anterior` class.
#' @param maps data.table of `id_run` and the `path` of each map.
#' @param coords The coordinates of an `evoland_db`: `id_coord`, `lon`, `lat`.
#' @param template SpatRaster that defines the grid of the maps.
#' @return `simulated_map()`: a vector of class codes parallel to the rows of `cells`.
#'   `read_lulc_maps()`: a data.table of `id_run`, `id_coord` and `id_lulc`.
#' @export
simulated_map <- function(run, changes, cells) {
  changed <- changes[.(run), on = "id_run", nomatch = NULL][id_coord %in% cells[["id_coord"]]]
  replace(
    cells[["anterior"]],
    match(changed[["id_coord"]], cells[["id_coord"]]),
    changed[["simulated"]]
  )
}

#' @rdname simulated_map
#' @export
read_lulc_maps <- function(maps, coords, template) {
  cell <- terra::cellFromXY(template, as.matrix(coords[, .(lon, lat)]))
  maps[,
    .(id_coord = coords[["id_coord"]], id_lulc = as.integer(terra::rast(path)[cell][[1]])),
    by = id_run
  ]
}

#' Outcome of Each Cell
#'
#' @inheritParams figure_of_merit
#' @return A character vector: `"hit"`, `"wrong hit"` (change to another class than observed),
#'   `"miss"`, `"false alarm"` or `"persistence"`.
#' @export
change_outcome <- function(anterior, observed, simulated) {
  is_observed <- anterior != observed
  is_simulated <- anterior != simulated
  data.table::fcase(
    is_observed & is_simulated & simulated == observed , "hit"         ,
    is_observed & is_simulated                         , "wrong hit"   ,
    is_observed                                        , "miss"        ,
    is_simulated                                       , "false alarm" ,
    default = "persistence"
  )
}

#' Row and Column of Each Cell
#'
#' @param x,y Numeric vectors: the cell centers.
#' @param resolution Cell size.
#' @return A list of the integer vectors `row`, counted from the north, and `col`.
#' @export
grid_position <- function(x, y, resolution) {
  list(
    row = as.integer(round((max(y) - y) / resolution)) + 1L,
    col = as.integer(round((x - min(x)) / resolution)) + 1L
  )
}

#' Variance Decomposition Over Estimators and Allocators
#'
#' Two-way analysis of variance of a metric of single maps; the replicates are the realisations of
#' each pairing.
#'
#' @param per_run data.table with one row per map: `estimator_label`, `allocator_label` and the
#'   metric.
#' @param metric Name of the metric.
#' @return A data.table of `component`, `sum_sq`, `share` and `p_value`.
#' @export
variance_shares <- function(per_run, metric) {
  fit <-
    stats::reformulate("estimator_label * allocator_label", response = metric) |>
    stats::aov(data = per_run) |>
    summary() |>
    _[[1]]
  data.table(
    component = c("estimator", "allocator", "interaction", "replicate (stochastic)"),
    sum_sq = fit[["Sum Sq"]],
    share = fit[["Sum Sq"]] / sum(fit[["Sum Sq"]]),
    p_value = fit[["Pr(>F)"]]
  )
}
