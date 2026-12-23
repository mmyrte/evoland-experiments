#' ---
#' title: "PIE benchmark: clumpy's Bayes-eKDE transition probabilities"
#' date: last-modified
#' number-sections: true
#' ---
#'
#' Estimates the transition potentials with [clumpy](https://github.com/mmyrte/clumpy): the
#' density of the predictors among the cells that made each transition from 1985 to 1991, by kernel
#' density estimation (`ekde`), turned into transition probabilities by Bayes' rule.
#'
#' Reads the predictors of evoland's learners from the database of `010` and writes the potentials
#' for 1991 into its `trans_pot_t`, under run 5000. The Python side is
#' `015-clumpy-kde/fit_predict.py`, which needs the repository's uv environment
#' (`?project_python`).

#| label: setup
#| output: false
library(evoland.plus)
library(evolandexp)
source("2026-09-model-comparison/common.r")
stopifnot("kde is not among PIE_ESTIMATORS" = "kde" %in% ESTIMATORS[["estimator"]])
ID_RUN_KDE <- ESTIMATORS[estimator == "kde", id_run]

db <- evoland_db$new(path = DB_PATH)
reset_timings("clumpy-kde")
work_dir <- file.path(OUTPUTS_DIR, "clumpy-kde-work")
unlink(work_dir, recursive = TRUE)
dir.create(work_dir, recursive = TRUE)
viable <- viable_transitions(db)

#' # Calibration and prediction data
#'
#' Per anterior class: its cells in 1985 with their predictors and their class in 1991, and its
#' cells in 1991 with their predictors.

#| label: data
cells_1985 <- pred_wide_v(db, id_period_anterior = 1L)
cells_1991 <- pred_wide_v(db, id_period_anterior = 2L)
# evoland.plus selects the same predictors for every transition
write_class_data <- function(anterior, posterior) {
  not_predictors <- c("id_period_anterior", "id_lulc_anterior", "id_lulc_posterior")
  train <- cells_1985[
    id_lulc_anterior == anterior
  ][,
    # a class change without a viable transition counts as persistence
    final := fifelse(id_lulc_posterior %in% posterior, id_lulc_posterior, id_lulc_anterior)
  ][,
    !..not_predictors
  ]
  fwrite(train, file.path(work_dir, sprintf("train_%d.csv", anterior)))
  cells_1991[id_lulc_anterior == anterior, !..not_predictors] |>
    fwrite(file.path(work_dir, sprintf("pred_%d.csv", anterior)))
  train[, .(cells = .N), by = final]
}
viable[, write_class_data(.BY[[1]], id_lulc_posterior), keyby = .(id_lulc_anterior)]

#' # Fit and predict

#| label: fit
fit <- processx::run(
  project_python(),
  c(file.path(PIE_DIR, "015-clumpy-kde", "fit_predict.py"), work_dir, ID_RUN_KDE)
)
class_times <-
  strsplit(fit[["stdout"]], "\n")[[1]] |>
  grep("^TIMING,", x = _, value = TRUE) |>
  sub("^TIMING,", "", x = _) |>
  fread(
    text = _,
    header = FALSE,
    col.names = c("id_lulc_anterior", "seconds", "n_train", "n_pred")
  )
stopifnot(
  "clumpy did not predict every anterior class" = {
    setequal(class_times[["id_lulc_anterior"]], viable[["id_lulc_anterior"]])
  }
)
class_times
class_times[,
  record_timing(
    "clumpy-kde",
    "fit_predict",
    seconds,
    paste0("id_lulc_anterior=", id_lulc_anterior)
  ),
  by = id_lulc_anterior
] |>
  invisible()

#' # Into `trans_pot_t`

#| label: commit
potentials <-
  class_times[["id_lulc_anterior"]] |>
  setNames(nm = _) |>
  lapply(\(class) fread(file.path(work_dir, sprintf("potentials_%d.csv", class)))) |>
  rbindlist(idcol = "id_lulc_anterior") |>
  _[, id_lulc_anterior := as.integer(id_lulc_anterior)] |>
  _[viable, on = .(id_lulc_anterior, id_lulc_posterior), nomatch = NULL]

# trans_pot_v() scales the potentials of a transition to its demand once and caps each cell's sum
# at 1. Bayes-eKDE puts many cells at that cap, so they would fall short of the demand; scaling
# and capping in turn until both hold leaves the other cells to make up for it.
demand <-
  db$fetch("trans_rates_t", id_run = 0L, where = "id_period = 3")[
    viable,
    on = "id_trans"
  ][
    cells_1991[, .N, by = id_lulc_anterior],
    on = "id_lulc_anterior",
    nomatch = NULL
  ][,
    .(id_trans, cells = rate * N)
  ]
scale_to_demand <- function(potentials, demand, tolerance = 0.01, max_iter = 1000L) {
  scaled <- potentials[demand, on = "id_trans"]
  for (i in seq_len(max_iter)) {
    scaled[, value := value * cells / sum(value), by = id_trans]
    scaled[, value := value / pmax(1, sum(value)), by = id_coord]
    if (scaled[, abs(sum(value) - cells[1]), by = id_trans][, max(V1) < tolerance]) {
      return(scaled[, !"cells"])
    }
  }
  stop("the potentials cannot meet the demand", call. = FALSE)
}
scaled <- scale_to_demand(potentials[value > 0], demand)
scaled[, .(id_run = ID_RUN_KDE, id_trans, id_period_post = 3L, id_coord, value)] |>
  as_trans_pot_t() |>
  db$commit("trans_pot_t", method = "upsert")
scaled[,
  .(n = .N, min = min(value), mean = mean(value), max = max(value), expected = sum(value)),
  by = id_trans
]
