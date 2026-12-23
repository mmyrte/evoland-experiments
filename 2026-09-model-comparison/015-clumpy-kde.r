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
id_preds <-
  db$trans_preds_t[id_run == 0L & is_selected == TRUE] |>
  with(split(id_pred, id_trans))
training_table <- function(id_trans) {
  db$pred_wide_train_v(
    id_trans = id_trans,
    id_pred = sort(id_preds[[as.character(id_trans)]])
  )
}

write_class_data <- function(anterior, transitions) {
  # the tables of the transitions of a class have the same cells and predictors
  tables <- lapply(transitions[["id_trans"]], training_table)
  made_transition <-
    setNames(tables, transitions[["id_lulc_posterior"]]) |>
    lapply(\(x) x[did_transition == TRUE, .(id_coord)]) |>
    rbindlist(idcol = "final")
  train <- tables[[1]][, !c("did_transition", "id_period_anterior")][,
    final := anterior
  ][
    made_transition,
    on = "id_coord",
    final := as.integer(i.final)
  ]
  fwrite(train, file.path(work_dir, sprintf("train_%d.csv", anterior)))
  db$pred_wide_predict_v(
    id_trans = transitions[["id_trans"]][1],
    id_period_anterior = 2L
  )[, !"id_lulc"] |>
    fwrite(file.path(work_dir, sprintf("pred_%d.csv", anterior)))
  train[, .(cells = .N), by = final]
}
viable[, write_class_data(id_lulc_anterior, .SD), keyby = .(id_lulc_anterior)]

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
potentials[, .(id_run = ID_RUN_KDE, id_trans, id_period_post = 3L, id_coord, value)] |>
  as_trans_pot_t() |>
  db$commit("trans_pot_t", method = "upsert")
potentials[,
  .(n = .N, min = min(value), mean = mean(value), max = max(value), expected = sum(value)),
  by = id_trans
]
