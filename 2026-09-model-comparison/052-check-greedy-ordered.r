#' ---
#' title: "PIE benchmark: evoland's greedy allocator, ordered, against lulcc's Ordered model"
#' date: last-modified
#' number-sections: true
#' ---
#'
#' A check outside the crossing: allocates every estimator's potentials with evoland's greedy
#' allocator in the fixed priority of lulcc's Ordered model (built, forest, other), as run
#' `estimator + 801`, and compares the map with that of lulcc (`estimator + 501`). lulcc fills net
#' class totals and evoland transition counts, so the maps may differ where gross change exceeds
#' net change.
#'
#' Needs the lulcc maps that `050-compare.r` imports. Writes
#' `figures/pie-greedy-ordered-vs-lulcc.csv`.

#| label: setup
#| output: false
library(evoland.plus)
library(evolandexp)
source("2026-09-model-comparison/common.r")
db <- evoland_db$new(path = DB_PATH)

checks <- ESTIMATORS[, .(
  estimator = label,
  id_run_parent = id_run,
  id_run_greedy = id_run + 800L + 1L,
  id_run_lulcc = id_run + ALLOCATORS[allocator == "ordered", offset] + 1L
)]

#| label: runs
db$runs_t[!id_run %in% checks[["id_run_greedy"]]] |>
  rbind(
    checks[, .(
      id_run = id_run_greedy,
      parent_id_run = id_run_parent,
      description = paste(estimator, "x greedy, ordered (check against lulcc Ordered)"),
      # branches off its estimator's run at period 3
      id_period_eval_start = 3L
    )],
    fill = TRUE
  ) |>
  as_runs_t() |>
  db$commit("runs_t", method = "overwrite")

#| label: allocate
#| output: false
priority <- viable_transitions(db)[
  order(
    match(id_lulc_posterior, LULC_CLASSES[c("built", "forest", "other")]),
    id_lulc_anterior
  )
]
priority
allocate(
  db,
  id_periods = 3L,
  allocator = alloc_greedy_spec(arbitration = "ordered", order = priority[["id_trans"]]),
  select_score = "no.crossval",
  select_maximize = TRUE,
  id_run = checks[["id_run_greedy"]],
  update_neighbors = FALSE
)

#' # Comparison

#| label: compare
classes_of <- function(id_run, id_period) {
  db$fetch(
    "lulc_data_t",
    id_run = id_run,
    where = paste("id_period =", id_period)
  )[, .(id_coord, id_lulc)]
}
anterior <- classes_of(0L, 2L)[, .(id_coord, anterior = id_lulc)]
compare_maps <- function(id_run_greedy, id_run_lulcc) {
  anterior[
    classes_of(id_run_greedy, 3L)[, .(id_coord, greedy = id_lulc)],
    on = "id_coord",
    nomatch = NULL
  ][
    classes_of(id_run_lulcc, 3L)[, .(id_coord, lulcc = id_lulc)],
    on = "id_coord",
    nomatch = NULL
  ][,
    `:=`(is_same = greedy == lulcc, is_changed = greedy != anterior | lulcc != anterior)
  ][, .(
    cells_same = mean(is_same),
    changed_greedy = sum(greedy != anterior),
    changed_lulcc = sum(lulcc != anterior),
    changed_either = sum(is_changed),
    changed_same = mean(is_same[is_changed]),
    built_gain_same = mean(lulcc[greedy == 2L & anterior != 2L] == 2L)
  )]
}

fom <- db$figure_of_merit_v(
  id_period_anterior = 2L,
  id_period_post = 3L,
  id_run_reference = ID_RUN_OBSERVED,
  id_run_simulated = checks[, c(id_run_greedy, id_run_lulcc)]
)
fom_of <- \(ids) fom[.(ids), on = "id_run", figure_of_merit]

comparison <- checks[,
  c(
    list(
      fom_greedy_ordered = fom_of(id_run_greedy),
      fom_lulcc_ordered = fom_of(id_run_lulcc)
    ),
    compare_maps(id_run_greedy, id_run_lulcc)
  ),
  by = .(estimator, id_run_greedy, id_run_lulcc)
]
comparison
fwrite(comparison, file.path(FIGURES_DIR, "pie-greedy-ordered-vs-lulcc.csv"))
