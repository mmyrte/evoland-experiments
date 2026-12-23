#' ---
#' title: "PIE benchmark: one set of potentials per estimator, for every allocator"
#' date: last-modified
#' number-sections: true
#' ---
#'
#' Brings the potentials of every estimator into the two forms the allocators read:
#'
#' 1. Transition potentials in evoland's `trans_pot_t`, under the run of the estimator. Those of
#'    `010` and `015-clumpy-kde.r` are there already; this step adds Dinamica's Weights of Evidence
#'    probabilities (`015-dinamica-woe.r`) as run 3000.
#' 2. Class probabilities (`?class_probability_raster`) for the allocators of class totals (`040`),
#'    from the potentials scaled to the demand: `outputs/suitability/<estimator>.tif`, one band per
#'    class.

#| label: setup
#| output: false
library(evoland.plus)
library(evolandexp)
source("2026-09-model-comparison/common.r")
db <- evoland_db$new(path = DB_PATH)
suitability_dir <- file.path(OUTPUTS_DIR, "suitability")
dir.create(suitability_dir, recursive = TRUE, showWarnings = FALSE)

viable <- viable_transitions(db)[order(id_lulc_anterior, id_lulc_posterior)]
viable
cells <- db$fetch("lulc_data_t", where = "id_run = 0 and id_period = 2")[,
  .(id_coord, anterior = id_lulc)
]

#' # Weights of Evidence into `trans_pot_t`

#| label: woe
if ("woe" %in% ESTIMATORS[["estimator"]]) {
  # one layer per transition, in the order of `viable`; the prefix is needed because numeric layer
  # names do not survive the extraction
  woe <-
    terra::rast(file.path(OUTPUTS_DIR, "maps", "dinamica-native", "probabilities.tif")) |>
    setNames(paste0("trans_", viable[["id_trans"]])) |>
    extract_using_coords_t(as_coords_t(db$fetch("coords_t"))) |>
    _[, .(id_trans = as.integer(sub("trans_", "", layer)), id_coord, value)] |>
    # only the cells that can make the transition
    _[viable, on = "id_trans"] |>
    _[cells, on = .(id_coord, id_lulc_anterior = anterior), nomatch = NULL] |>
    _[!is.na(value)]
  woe[, .(
    id_run = ESTIMATORS[estimator == "woe", id_run],
    id_trans,
    id_period_post = 3L,
    id_coord,
    value
  )] |>
    as_trans_pot_t() |>
    db$commit("trans_pot_t", method = "upsert")
  print(woe[, .(n = .N, min = min(value), mean = mean(value), max = max(value)), by = id_trans])
}

#' # Class probability maps
#'
#' The expected number of cells per class should equal the demanded total of 1999.

#| label: class-probabilities
#| fig-asp: 0.35
write_class_probabilities <- function(estimator, id_run, label) {
  probs <-
    db$adjusted_trans_pot_v(3L, id_run = id_run) |>
    potentials_long(viable) |>
    class_probability_raster(cells, LULC_CLASSES, db$coords_minimal) |>
    setNames(names(LULC_CLASSES))
  terra::writeRaster(
    probs,
    file.path(suitability_dir, paste0(estimator, ".tif")),
    overwrite = TRUE
  )
  terra::plot(probs, nc = 3, main = paste(label, names(LULC_CLASSES)))
  terra::global(probs, "sum", na.rm = TRUE)[["sum"]] |>
    round() |>
    setNames(names(LULC_CLASSES)) |>
    as.list()
}
ESTIMATORS[, write_class_probabilities(estimator, id_run, label), by = .(estimator, id_run, label)]
