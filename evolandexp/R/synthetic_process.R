#' Synthetic Land Use Change Process
#'
#' The steps of [evoland.plus::synthetic_landscape()], for landscapes that it cannot make: grids that
#' are not square, and maps that are changed between the steps. `make_drivers()` makes the drivers,
#' `make_landscape()` the initial map, `step_process()` draws the map of the next period and
#' `smooth_field()` is a random field in \\[0, 1\\]. They call internal functions of `evoland.plus`,
#' so they hold for the version pinned in `rproject.toml`.
#'
#' `neighbor_share()` is the share of a class in the 5 x 5 neighborhood, a term of the process.
#' `SYNTHETIC_COLORS` are the colors of the classes on a map.
#'
#' @param template SpatRaster that defines the grid.
#' @param drivers List of SpatRasters, as returned by `make_drivers()`.
#' @param map SpatRaster of class codes.
#' @param class Class code.
#' @param w Side of the moving window in cells.
#' @return `make_drivers()`: a list of the SpatRasters `accessibility`, `site_quality` and
#'   `random_nuisance`, each scaled to \\[0, 1\\]. The others: a SpatRaster.
#' @name synthetic_process
NULL

#' @rdname synthetic_process
#' @export
SYNTHETIC_COLORS <- data.frame(
  value = 1:4,
  color = c("#91B690", "#EB9486", "#F3DE8A", "#CBC6D2")
)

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
step_process <- function(map, drivers) {
  evoland.plus:::synthetic_step(map, evoland.plus:::synthetic_probabilities(map, drivers))
}

#' @rdname synthetic_process
#' @export
smooth_field <- function(template, w) evoland.plus:::smooth_field(template, w)

#' @rdname synthetic_process
#' @export
neighbor_share <- function(map, class) {
  terra::focal(map == class, w = 5, fun = mean, na.rm = TRUE)
}

#' Backcast Database on a Synthetic Landscape
#'
#' `create_synthetic_db()` creates an `evoland.plus` database with the classes, the grid and the
#' 10-year periods of a synthetic landscape. The last period is flagged as extrapolated, so that
#' calibration never sees it. `declare_predictors()` registers predictors by name.
#' `maps_to_long()` reads the maps of consecutive periods at the coordinates of the database,
#' `predictor_rows()` the predictors of one period. `true_probabilities()` brings the
#' `probabilities` of [evoland.plus::synthetic_landscape()] for one period to the coordinates of the
#' database. `keep_modeled_transitions()` marks the transitions without a fitted model as not viable.
#' `viable_transitions()` returns the viable ones.
#'
#' @param path Path of the database, which is overwritten.
#' @param template SpatRaster that defines the grid.
#' @param n_observed Number of observed periods.
#' @param maps SpatRaster of class codes, one layer per period.
#' @param landscape Return value of [evoland.plus::synthetic_landscape()].
#' @param pred_names Names of the predictors, whose ids follow this order.
#' @param layers SpatRaster with one layer per predictor, named after it.
#' @param id_period Period the predictors belong to; 0 for static ones.
#' @param db The `evoland_db`.
#' @param models The table of fitted models returned by [evoland.plus::fit_full_models()].
#' @return `create_synthetic_db()`: the `evoland_db`. `maps_to_long()`: a data.table of `id_coord`,
#'   `id_period` and `id_lulc`. `predictor_rows()`: the rows for `pred_data_t`.
#'   `true_probabilities()`: a data.table of `id_coord`, `id_lulc_anterior`, posterior `class` and
#'   probability `q`.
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
  stats::setNames(maps, paste0("id_period=", seq_len(terra::nlyr(maps)))) |>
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
  terra::extract(layers, evoland.plus::as_coords_t(db$coords_minimal)) |>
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
true_probabilities <- function(landscape, db, id_period) {
  coords <- db$coords_minimal[, .(
    id_coord,
    cell = terra::cellFromXY(landscape[["lulc"]], cbind(lon, lat))
  )]
  landscape[["probabilities"]][
    .(target),
    on = "id_period",
    env = list(target = I(id_period))
  ][
    coords,
    on = "cell",
    .(id_coord, id_lulc_anterior, class = id_lulc_posterior, q = probability),
    nomatch = NULL
  ]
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
