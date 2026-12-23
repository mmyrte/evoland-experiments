#' Synthetic Land Use Change Process
#'
#' The process of [evoland.plus::synthetic_landscape()], step by step. That function returns the
#' simulated maps; the experiments also need the probabilities the change was drawn from, the
#' next period of a given map, and grids that are not square.
#'
#' `synthetic_template()` makes the square grid of 100 m cells, `make_drivers()` the drivers and
#' `make_landscape()` the initial map. `step_process()` draws the map of the next period.
#' `true_probs()` returns the exact probability of each transition in that draw. The two transitions
#' of a class are drawn one after the other, so the second one gets at most what the first leaves.
#' `neighbor_share()` is the share of a class in the 5 x 5 neighborhood, `smooth_field()` a random
#' field in \[0, 1\]. `plot_synthetic_maps()` plots the maps of consecutive periods.
#'
#' All but the probabilities call internal functions of `evoland.plus`, so they hold for the version
#' pinned in `rproject.toml`.
#'
#' @param n_grid Cells per side.
#' @param template SpatRaster that defines the grid.
#' @param drivers List of SpatRasters, as returned by `make_drivers()`.
#' @param map SpatRaster of class codes.
#' @param maps List of SpatRasters of class codes, one per period.
#' @param class Class code.
#' @param w Side of the moving window in cells.
#' @return `make_drivers()`: a list of the SpatRasters `accessibility`, `site_quality` and
#'   `random_nuisance`, each scaled to \[0, 1\]. `true_probs()`: a data.table of the raster `cell`,
#'   `id_lulc_anterior`, `class` (posterior) and probability `q`. The others: a SpatRaster.
#' @name synthetic_process
NULL

#' @rdname synthetic_process
#' @export
synthetic_template <- function(n_grid) {
  terra::rast(
    crs = "EPSG:2056",
    extent = terra::ext(c(
      xmin = 2697000,
      xmax = 2697000 + n_grid * 100,
      ymin = 1252000,
      ymax = 1252000 + n_grid * 100
    )),
    resolution = 100
  )
}

#' @rdname synthetic_process
#' @export
make_drivers <- function(template) evoland.plus:::synthetic_drivers(template)

#' @rdname synthetic_process
#' @export
make_landscape <- function(template, drivers) {
  evoland.plus:::synthetic_initial_map(template, drivers)
}

#' @rdname synthetic_process
#' @export
step_process <- function(map, drivers) evoland.plus:::synthetic_step(map, drivers)

#' @rdname synthetic_process
#' @export
true_probs <- function(map, drivers) {
  anterior <- terra::values(map, mat = FALSE)
  # in the order the transitions are drawn
  evoland.plus:::synthetic_transitions(map, drivers) |>
    lapply(function(transition) {
      at_risk <- which(anterior == transition[["from"]])
      data.table(
        cell = at_risk,
        id_lulc_anterior = transition[["from"]],
        class = transition[["to"]],
        p = terra::values(transition[["p"]], mat = FALSE)[at_risk]
      )
    }) |>
    data.table::rbindlist() |>
    _[, lower := cumsum(c(0, p[-.N])), by = cell] |>
    _[, .(cell, id_lulc_anterior, class, q = pmin(p, pmax(0, 1 - lower)))]
}

#' @rdname synthetic_process
#' @export
neighbor_share <- function(map, class) {
  terra::focal(map == class, w = 5, fun = mean, na.rm = TRUE)
}

#' @rdname synthetic_process
#' @export
smooth_field <- function(template, w) evoland.plus:::smooth_field(template, w)

#' @rdname synthetic_process
#' @export
plot_synthetic_maps <- function(maps) {
  terra::rast(maps) |>
    stats::setNames(paste("period", seq_along(maps))) |>
    terra::plot(
      nc = length(maps),
      col = data.frame(value = 1:4, color = c("#91B690", "#EB9486", "#F3DE8A", "#CBC6D2"))
    )
}

#' Backcast Database on a Synthetic Landscape
#'
#' `create_synthetic_db()` creates an `evoland.plus` database with the classes, the grid and the
#' 10-year periods of a synthetic landscape. The last period is flagged as extrapolated, so that
#' calibration never sees it. `declare_predictors()` registers predictors by name.
#' `maps_to_long()` reads the maps of consecutive periods at the coordinates of the database,
#' `predictor_rows()` the predictors of one period, and `raster_cells()` locates the coordinates in
#' the raster. `keep_modeled_transitions()` marks the transitions without a fitted model as not viable.
#' `viable_transitions()` returns the viable ones.
#'
#' @param path Path of the database, which is overwritten.
#' @param template SpatRaster that defines the grid.
#' @param n_observed Number of observed periods.
#' @param maps List of SpatRasters of class codes, one per period.
#' @param pred_names Names of the predictors, whose ids follow this order.
#' @param layers Named list of SpatRasters, one per predictor.
#' @param id_period Period the predictors belong to; 0 for static ones.
#' @param db The `evoland_db`.
#' @param models The table of fitted models returned by [evoland.plus::fit_full_models()].
#' @return `create_synthetic_db()`: the `evoland_db`. `maps_to_long()`: a data.table of `id_coord`,
#'   `id_period` and `id_lulc`. `predictor_rows()`: the rows for `pred_data_t`. `raster_cells()`: a data.table of `id_coord` and `cell`.
#'   `keep_modeled_transitions()` and `viable_transitions()`: a data.table of `id_trans`,
#'   `id_lulc_anterior` and `id_lulc_posterior`.
#' @export
create_synthetic_db <- function(path, template, n_observed = 2L) {
  unlink(path, recursive = TRUE)
  db <- evoland.plus::evoland_db$new(path = path)
  db$lulc_meta_t <- evoland.plus::as_lulc_meta_t(list(
    forest = list(pretty_name = "Forest"),
    arable = list(pretty_name = "Arable Land"),
    urban = list(pretty_name = "Urban Areas"),
    static = list(pretty_name = "Immutable")
  ))
  db$coords_t <- evoland.plus::as_coords_t(template)
  db$periods_t <- evoland.plus::periods_t(
    period_length_str = "P10Y",
    start_observed = "2000-01-01",
    end_observed = sprintf("%d-01-01", 2000L + 10L * (n_observed - 1L)),
    end_extrapolated = sprintf("%d-01-01", 2000L + 10L * n_observed)
  )
  stopifnot(
    "only the last period must be extrapolated" = {
      identical(db$periods_t[is_extrapolated == TRUE, id_period], n_observed + 1L)
    }
  )
  db
}

#' @rdname create_synthetic_db
#' @export
maps_to_long <- function(maps, db) {
  terra::rast(maps) |>
    stats::setNames(paste0("id_period=", seq_along(maps))) |>
    terra::extract(evoland.plus::as_coords_t(db$coords_minimal)) |>
    _[, .(
      id_coord,
      id_period = as.integer(sub(".*[^0-9]", "", layer)),
      id_lulc = value
    )]
}

#' @rdname create_synthetic_db
#' @export
declare_predictors <- function(pred_names, db) {
  db$pred_meta_t <-
    stats::setNames(nm = pred_names) |>
    lapply(\(name) list(description = "synthetic", data_type = "float")) |>
    evoland.plus::as_pred_meta_t()
}

#' @rdname create_synthetic_db
#' @export
predictor_rows <- function(layers, db, id_period = 0L) {
  pred_meta <- db$pred_meta_t
  unname(layers) |>
    terra::rast() |>
    stats::setNames(names(layers)) |>
    terra::extract(evoland.plus::as_coords_t(db$coords_minimal)) |>
    _[,
      .(
        id_coord,
        id_run = 0L,
        id_period = id_period,
        id_pred = pred_meta[["id_pred"]][match(as.character(layer), pred_meta[["name"]])],
        value
      )
    ]
}

#' @rdname create_synthetic_db
#' @export
raster_cells <- function(db, template) {
  db$coords_minimal[, .(
    id_coord,
    cell = terra::cellFromXY(template, cbind(lon, lat))
  )]
}

#' @rdname create_synthetic_db
#' @export
keep_modeled_transitions <- function(db, models) {
  is_modeled <- !vapply(models[["learner_full"]], is.null, logical(1))
  not_modeled <- setdiff(viable_transitions(db)[["id_trans"]], models[["id_trans"]][is_modeled])
  if (length(not_modeled) > 0L) {
    db$trans_viability_t <-
      data.table(id_run = 0L, id_trans = not_modeled, is_viable = FALSE) |>
      evoland.plus::as_trans_viability_t()
  }
  viable_transitions(db)
}

#' @rdname create_synthetic_db
#' @export
viable_transitions <- function(db) {
  evoland.plus::trans_meta_v(db)[
    is_viable == TRUE,
    .(id_trans, id_lulc_anterior, id_lulc_posterior)
  ]
}
