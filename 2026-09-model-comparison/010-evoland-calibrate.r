#' ---
#' title: "PIE benchmark: evoland.plus set-up and calibration"
#' date: last-modified
#' number-sections: true
#' ---
#'
#' Builds the evoland database of the benchmark from `data/` and calibrates on 1985 → 1991: the
#' allocation parameters, and evoland's estimators of the transition potentials (logistic
#' regression, random forest, naive Bayes). Registers the runs of every estimator × allocator
#' pairing (`common.r`), so that the `030-` steps can allocate them.
#'
#' 1999 is flagged as extrapolated and stored in a run of its own, so no model or allocator can
#' read it; only its transition counts enter, as the demand.
#'
#' Writes the database, and `outputs/alloc_params_viable.csv` for the steps outside evoland.

#| label: setup
#| output: false
library(evoland.plus)
library(evolandexp)
library(terra)
library(mlr3learners)
source("2026-09-model-comparison/common.r")

unlink(DB_PATH, recursive = TRUE)
reset_timings("evoland")
db <- evoland_db$new(path = DB_PATH)

lu <- terra::rast(lapply(names(ID_PERIODS), read_lu)) |>
  setNames(paste0("lu_", names(ID_PERIODS)))
ef <- terra::rast(file.path(DATA_DIR, paste0("ef_00", 1:3, ".tif"))) |>
  setNames(paste0("ef_00", 1:3))

#' # Domain

#| label: domain
db$lulc_meta_t <- create_lulc_meta_t(list(
  forest = list(pretty_name = "Forest", src_classes = 1L),
  built = list(pretty_name = "Built", src_classes = 2L),
  other = list(pretty_name = "Other", src_classes = 3L)
))

db$coords_t <- create_coords_t_square(
  epsg = 26986L,
  extent = terra::ext(lu),
  resolution = terra::res(lu)[1]
)

# the periods differ in length, which has no effect, since the demand is given as counts
db$periods_t <- as_periods_t(data.table(
  id_period = 0:3,
  start_date = as.Date(c("1991-12-31", "1980-01-01", "1986-01-01", "1992-01-01")),
  end_date = as.Date(c("1991-12-31", "1985-12-31", "1991-12-31", "1999-12-31")),
  is_extrapolated = c(FALSE, FALSE, FALSE, TRUE)
))
db$periods_t

#' # Data

#| label: lulc
lulc <- extract_using_coords_t(lu, db$coords_t)[, .(
  id_coord,
  id_period = ID_PERIODS[sub("lu_", "", layer)],
  id_lulc = as.integer(value)
)]
lulc[, .N, keyby = .(id_period, id_lulc)]

db$lulc_data_t <-
  lulc[id_period <= 2L, .(id_run = 0L, id_coord, id_period, id_lulc)] |>
  as_lulc_data_t()

#' Only the coordinates with land use are kept: the study area covers 53 % of its bounding
#' rectangle.

#| label: prune-coords
as_coords_t(db$fetch("coords_t"))[id_coord %in% lulc[["id_coord"]]] |>
  db$commit("coords_t", method = "overwrite")
db$row_count("coords_t")

#' The factors are static (period 0). evoland adds the number of cells of each class within 150 m
#' and between 150 and 500 m.

#| label: predictors
pretty_names <- list(
  pie = c("Elevation", "Slope", "Distance to built land 1985"),
  synthetic = c("Accessibility", "Site quality", "Distance to built land 1985")
)[[DATASET]]
db$pred_meta_t <-
  lapply(pretty_names, \(name) list(pretty_name = name, data_type = "float")) |>
  setNames(names(ef)) |>
  create_pred_meta_t()
db$pred_data_t <-
  extract_using_coords_t(ef, db$coords_minimal)[, .(
    id_coord,
    id_run = 0L,
    id_period = 0L,
    id_pred = match(as.character(layer), names(ef)),
    value
  )] |>
  as_pred_data_t()

timed("evoland", "neighbours", {
  db$set_neighbors(max_distance = 500, distance_breaks = c(0, 150, 500), quiet = TRUE)
  db$generate_neighbor_predictors()
})
db$pred_meta_t

#' # Transitions and allocation parameters, from 1985 → 1991

#| label: trans-meta
db$trans_meta_t <- create_trans_meta_t(db$trans_v(), min_cardinality_abs = 20)
db$trans_meta_t
db$set_full_trans_preds()
viable <- viable_transitions(db)

#| label: runs
members <- crossing_members()
members[, .N, by = .(estimator, allocator)]
rbind(
  data.table(
    id_run = c(0L, ID_RUN_OBSERVED),
    parent_id_run = c(NA_integer_, 0L),
    description = c("calibration base: observed 1985, 1991", "observed 1999 (validation only)")
  ),
  ESTIMATORS[, .(id_run, parent_id_run = 0L, description = paste(label, "potentials"))],
  members[, .(
    id_run,
    parent_id_run = id_run_parent,
    description = paste(estimator_label, "x", allocator_label, "realisation", member),
    # allocate() seeds a realisation from rng_seed and branches it off its parent at period 3
    rng_seed = seed,
    id_period_eval_start = 3L
  )],
  fill = TRUE
) |>
  as_runs_t() |>
  db$commit("runs_t", method = "overwrite")

db$lulc_data_t <-
  lulc[id_period == 3L, .(id_run = ID_RUN_OBSERVED, id_coord, id_period, id_lulc)] |>
  as_lulc_data_t()

#| label: alloc-params
db$alloc_params_t <- timed("evoland", "alloc_params", db$create_alloc_params_t())
db$alloc_params_t
db$alloc_params_t[
  viable,
  on = "id_trans"
][
  order(id_lulc_anterior, id_lulc_posterior),
  .(
    id_lulc_anterior,
    id_lulc_posterior,
    frac_expander,
    mean_patch_size,
    patch_size_variance,
    patch_isometry
  )
] |>
  fwrite(file.path(OUTPUTS_DIR, "alloc_params_viable.csv"))

#' # Demand: observed quantities 1991 → 1999

#| label: demand
observed_rates <-
  lulc[
    id_period == 2L,
    .(id_coord, anterior = id_lulc)
  ][
    lulc[id_period == 3L, .(id_coord, observed = id_lulc)],
    on = "id_coord"
  ] |>
  observed_transitions()
rates <- viable[observed_rates, on = .(id_lulc_anterior, id_lulc_posterior), nomatch = NULL]
db$trans_rates_t <-
  rates[, .(id_run = 0L, id_period = 3L, id_trans, count, rate)] |>
  as_trans_rates_t()
rates

#' Change that evoland's models cannot produce, because its transition is not viable:
observed_rates[, sum(count)] - rates[, sum(count)]

#' # Transition models

#| label: fit
learners <- list(
  log_reg = mlr3::lrn("classif.log_reg", predict_type = "prob"),
  ranger = mlr3::lrn(
    "classif.ranger",
    predict_type = "prob",
    num.trees = 500,
    min.node.size = 50,
    seed = 2000L # set.seed() alone does not make the forest reproducible
  ),
  naive_bayes = mlr3::lrn("classif.naive_bayes", predict_type = "prob")
)
selected_preds <- db$fetch("trans_preds_t", id_run = 0L)[is_selected == TRUE, .(id_pred, id_trans)]

# fits an estimator in its own run and writes its potentials there; returns the modeled transitions
calibrate_estimator <- function(name, id_run) {
  # fit_full_models() reads the predictors selected in the run it fits
  db$trans_preds_t <- as_trans_preds_t(selected_preds[, .(id_run = id_run, id_pred, id_trans)])
  trans_models <- timed(
    "evoland",
    paste0("fit_", name),
    db$fit_full_models(learner = learners[[name]], id_run = id_run)
  )
  db$trans_models_t <- trans_models
  timed(
    "evoland",
    paste0("predict_", name),
    db$predict_trans_pot(
      id_period_post = 3L,
      select_score = "no.crossval",
      select_maximize = TRUE,
      force = TRUE,
      id_run = id_run
    )
  )
  trans_models[!vapply(learner_full, is.null, logical(1)), unique(id_trans)]
}
ESTIMATORS[
  estimator %in% names(learners),
  .(modeled_transitions = toString(calibrate_estimator(estimator, id_run))),
  by = .(estimator, id_run)
]
