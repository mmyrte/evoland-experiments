#' ---
#' title: "PIE benchmark: comparison across tools"
#' date: last-modified
#' number-sections: true
#' ---
#'
#' Imports the maps made outside the evoland database (lulcc, CLUinPy, standalone Dinamica) and
#' scores every map of the estimator × allocator crossing and of the tools as shipped against the
#' observed 1999: figure of merit (Pontius et al. 2008), quantity and allocation disagreement
#' (Pontius & Millones 2011), gross change, and fuzzy similarity of the built-land gains (Hagen
#' 2003). Also tabulates the variance of the figure of merit by estimator and allocator, and the
#' wall times.
#'
#' Writes tables to `figures/` and every map and potential to `results/` (described in the last
#' section), from which `051-validation-metrics.r` and the `060-` steps work without the database.

#| label: setup
#| output: false
library(evoland.plus)
library(evolandexp)
source("2026-09-model-comparison/common.r")
db <- evoland_db$new(path = DB_PATH)
write_table <- \(x, file) fwrite(x, file.path(FIGURES_DIR, file))

#' # Ensembles

#| label: ensembles
as_shipped_members <- NATIVE_PIPELINES[,
  .(member = seq_len(n_members)),
  by = .(native, id_run_parent = id_run, offset, estimator_label, allocator_label)
][, .(
  estimator = native,
  allocator = native,
  estimator_label,
  allocator_label,
  member,
  id_run = id_run_parent + offset + member,
  id_run_parent,
  as_shipped = TRUE,
  maps = file.path(OUTPUTS_DIR, "maps", native)
)]
members <-
  crossing_members()[, .(
    estimator,
    allocator,
    estimator_label,
    allocator_label,
    member,
    id_run,
    id_run_parent,
    as_shipped = FALSE,
    # evoland's own allocators wrote into the database
    maps = fifelse(
      allocator %in% c("clue-s", "ordered", "clumondo"),
      external_maps_dir(allocator, estimator),
      NA_character_
    )
  )] |>
  rbind(as_shipped_members) |>
  _[,
    ensemble := paste0(
      estimator_label,
      " × ",
      allocator_label,
      fifelse(as_shipped, " (as shipped)", "")
    )
  ]
members[, .(n_members = .N), by = .(ensemble, estimator_label, allocator_label, as_shipped)]
labels <- members[, .(id_run, ensemble)]

#' # Import the maps made outside the database

#| label: import
imported <- members[!is.na(maps)]
runs <- db$runs_t
# the parents of the tools as shipped, which have no run yet
parents_missing <- setdiff(imported[["id_run_parent"]], runs[["id_run"]])
rbind(
  runs[!id_run %in% imported[["id_run"]]],
  data.table(
    id_run = parents_missing,
    parent_id_run = 0L,
    description = paste("parent of the as-shipped runs", parents_missing)
  ),
  imported[, .(
    id_run,
    parent_id_run = id_run_parent,
    description = paste(ensemble, "realisation", member)
  )],
  fill = TRUE
) |>
  as_runs_t() |>
  db$commit("runs_t", method = "overwrite")

coords <- as_coords_t(db$fetch("coords_t"))
template <- read_lu(1991)
# one commit per ensemble
for (dir in unique(imported[["maps"]])) {
  imported[maps == dir, .(id_run, path = file.path(dir, sprintf("r%02d.tif", member)))] |>
    read_lulc_maps(coords, template) |>
    _[!is.na(id_lulc), .(id_run, id_coord, id_period = 3L, id_lulc)] |>
    as_lulc_data_t() |>
    db$commit("lulc_data_t", method = "upsert")
}

#| label: maps
# all maps side by side, one column per run
maps_1999 <-
  db$fetch(
    "lulc_data_t",
    where = db$interpolate_sql(
      "id_period = 3 and id_run in ({c(ID_RUN_OBSERVED, members$id_run)*})"
    )
  ) |>
  dcast(id_coord ~ id_run, value.var = "id_lulc")
stopifnot(
  "maps are missing from the database" = {
    all(members[["id_run"]] %in% names(maps_1999))
  }
)
cells <-
  coords[, .(id_coord, x = lon, y = lat)][
    db$fetch("lulc_data_t", where = "id_run = 0 and id_period = 2")[,
      .(id_coord, anterior = id_lulc)
    ][
      maps_1999[, .(id_coord, observed = get(as.character(ID_RUN_OBSERVED)))],
      on = "id_coord"
    ],
    on = "id_coord"
  ][,
    c("row", "col") := grid_position(x, y, resolution = terra::res(template)[1])
  ] |>
  setcolorder(c("id_coord", "x", "y", "row", "col", "anterior", "observed"))
changes <- lapply(
  members[, setNames(as.character(id_run), id_run)],
  \(run) {
    cells[, .(id_coord, anterior, simulated = maps_1999[[run]])][
      anterior != simulated,
      .(id_coord, simulated)
    ]
  }
) |>
  rbindlist(idcol = "id_run") |>
  _[, id_run := as.integer(id_run)]

#' # Figure of merit
#'
#' Of the mean counts of an ensemble, against the value expected from random allocation of the same
#' quantities.

#| label: fom
figure_of_merit_of <- function(by_transition = FALSE) {
  db$figure_of_merit_v(
    id_period_anterior = 2L,
    id_period_post = 3L,
    id_run_reference = ID_RUN_OBSERVED,
    id_run_simulated = members[["id_run"]],
    by_transition = by_transition
  )
}
fom <- figure_of_merit_of()[members, on = "id_run"]
fom_ensemble <- fom[,
  .(
    hits = mean(hits),
    wrong_hits = mean(wrong_hits),
    misses = mean(misses),
    false_alarms = mean(false_alarms),
    fom_sd = sd(figure_of_merit),
    fom_min = min(figure_of_merit),
    fom_max = max(figure_of_merit),
    figure_of_merit_null = mean(figure_of_merit_null)
  ),
  by = .(ensemble, estimator_label, allocator_label, as_shipped)
][,
  `:=`(
    figure_of_merit = hits / (hits + wrong_hits + misses + false_alarms),
    producers_accuracy = hits / (hits + wrong_hits + misses),
    users_accuracy = hits / (hits + wrong_hits + false_alarms)
  )
][,
  skill_over_null := figure_of_merit / figure_of_merit_null
][
  order(-figure_of_merit)
]
fom_ensemble[, .(
  ensemble,
  figure_of_merit,
  fom_sd,
  null = figure_of_merit_null,
  skill_over_null,
  producers_accuracy,
  users_accuracy
)] |>
  knitr::kable(digits = c(0, 4, 4, 4, 2, 3, 3))

fom_by_transition <- figure_of_merit_of(by_transition = TRUE)[
  labels,
  on = "id_run"
][,
  .(
    observed = mean(observed),
    simulated = mean(simulated),
    hits = mean(hits),
    figure_of_merit = mean(hits) / (mean(observed) + mean(simulated) - mean(hits)),
    figure_of_merit_null = mean(figure_of_merit_null)
  ),
  by = .(ensemble, id_lulc_anterior, id_lulc_posterior)
]
dcast(
  fom_by_transition,
  id_lulc_anterior + id_lulc_posterior ~ ensemble,
  value.var = "simulated"
)

#' # Quantity and allocation disagreement, gross change

#| label: disagreement
disagreement_of <- function(simulated, observed) {
  n_cells <- length(observed)
  quantity <- sum(abs(tabulate(simulated, 3L) - tabulate(observed, 3L)) / n_cells) / 2
  total <- mean(simulated != observed)
  list(quantity = quantity, allocation = total - quantity, total = total)
}
disagreement_ensemble <- members[,
  c(
    disagreement_of(maps_1999[[as.character(id_run)]], cells[["observed"]]),
    gross_change = sum(maps_1999[[as.character(id_run)]] != cells[["anterior"]])
  ),
  by = .(ensemble, id_run)
][,
  lapply(.SD, mean),
  by = ensemble,
  .SDcols = !"id_run"
]
disagreement_ensemble[order(total)]

#' The observed gross change:
cells[, sum(observed != anterior)]

#' Mean number of simulated transitions per map, and the observed. The allocators of class totals
#' need not reproduce the latter.

#| label: transitions
transitions_ensemble <- changes[
  cells,
  on = "id_coord",
  transition := paste0(i.anterior, "->", simulated)
][
  labels,
  on = "id_run"
][,
  .(n_cells = .N / uniqueN(id_run)),
  by = .(ensemble, transition)
]
rbind(
  transitions_ensemble,
  cells[
    anterior != observed,
    .(ensemble = "observed", n_cells = .N),
    by = .(transition = paste0(anterior, "->", observed))
  ],
  use.names = TRUE
) |>
  dcast(ensemble ~ transition, value.var = "n_cells", fill = 0)

#' # Fuzzy similarity of the built-land gains
#'
#' Hagen's fuzzy similarity of differences for forest → built and other → built, in a window of 11
#' cells with exponential decay.

#| label: fuzzy
# the forked workers must not touch the database connection
coords_minimal <- db$coords_minimal
map_of <- function(classes) {
  data.table(id_coord = cells[["id_coord"]], id_lulc = classes) |>
    tabular_to_raster(coords_minimal)
}
map_1991 <- map_of(cells[["anterior"]])
map_1999 <- map_of(cells[["observed"]])
built_similarity <- function(run) {
  simulated <- map_of(maps_1999[[as.character(run)]])
  similarity_from <- function(class) {
    calc_transition_similarity(
      map_1991,
      map_1999,
      simulated,
      from_class = class,
      to_class = LULC_CLASSES[["built"]],
      window_size = 11L,
      use_exp_decay = TRUE,
      decay_divisor = 2
    )[["similarity"]]
  }
  data.table(id_run = run, `1->2` = similarity_from(1L), `3->2` = similarity_from(3L))
}
fuzzy_ensemble <-
  parallel::mclapply(members[["id_run"]], built_similarity, mc.cores = N_WORKERS) |>
  rbindlist() |>
  _[labels, on = "id_run"] |>
  _[, .(`1->2` = mean(`1->2`), `3->2` = mean(`3->2`)), keyby = ensemble]
fuzzy_ensemble

#' # Estimator × allocator variance decomposition
#'
#' Over the crossing without the greedy allocator, which is deterministic.

#| label: anova
fom_shares <-
  fom[as_shipped == FALSE & allocator_label != "greedy"] |>
  variance_shares("figure_of_merit")
fom_shares
dcast(
  fom[as_shipped == FALSE],
  estimator_label ~ allocator_label,
  value.var = "figure_of_merit",
  fun.aggregate = mean
)

#' # Wall time

#| label: timings
timings <-
  list.files(OUTPUTS_DIR, pattern = "^timings-.*\\.csv$", full.names = TRUE) |>
  lapply(fread) |>
  rbindlist() |>
  _[,
    .(n = .N, total_s = sum(seconds), median_s = median(seconds)),
    keyby = .(tool, stage)
  ]
timings

#| label: write
write_table(fom, "pie-fom-per-run.csv")
fom_ensemble[disagreement_ensemble, on = "ensemble"][fuzzy_ensemble, on = "ensemble"] |>
  write_table("pie-ensemble-summary.csv")
write_table(fom_by_transition, "pie-fom-by-transition.csv")
write_table(transitions_ensemble, "pie-simulated-transitions.csv")
write_table(fom_shares, "pie-variance-shares.csv")
write_table(timings, "pie-timings.csv")

#' # Maps and potentials for the metrics and the plots
#'
#' | file in `results/` | content |
#' | --- | --- |
#' | `cells.parquet` | one row per cell of the study area: `id_coord`, center `x`, `y`, grid `row`, `col`, class in 1991 (`anterior`) and observed 1999 (`observed`) |
#' | `runs.csv` | every simulated map: `id_run`, `ensemble`, `estimator`, `allocator` (codes and labels), `member`, `as_shipped`, `id_run_parent` (the estimator's run) |
#' | `changes.parquet` | the simulated 1999 maps, sparse: `id_run`, `id_coord`, `simulated` for the cells whose class differs from 1991 |
#' | `potentials.parquet` | each estimator's adjusted potentials of the viable transitions: `id_run_parent`, `id_coord`, posterior `class`, `p` |
#' | `viable.csv` | the viable transitions, `from`, `to` |

#| label: write-results
dir.create(RESULTS_DIR, showWarnings = FALSE)
viable <- viable_transitions(db)
potentials <-
  ESTIMATORS[, setNames(id_run, id_run)] |>
  lapply(\(run) potentials_long(db$adjusted_trans_pot_v(3L, id_run = run), viable)) |>
  rbindlist(idcol = "id_run_parent") |>
  _[, id_run_parent := as.integer(id_run_parent)]

arrow::write_parquet(cells, file.path(RESULTS_DIR, "cells.parquet"))
members[, .(
  id_run,
  ensemble,
  estimator,
  estimator_label,
  allocator,
  allocator_label,
  member,
  as_shipped,
  id_run_parent
)] |>
  fwrite(file.path(RESULTS_DIR, "runs.csv"))
arrow::write_parquet(
  changes[, .(id_run, id_coord, simulated)],
  file.path(RESULTS_DIR, "changes.parquet")
)
arrow::write_parquet(potentials, file.path(RESULTS_DIR, "potentials.parquet"))
viable[, .(from = id_lulc_anterior, to = id_lulc_posterior)] |>
  fwrite(file.path(RESULTS_DIR, "viable.csv"))
