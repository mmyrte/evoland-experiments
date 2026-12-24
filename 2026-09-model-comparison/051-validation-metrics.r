#' ---
#' title: "PIE benchmark: validation metrics compared"
#' date: last-modified
#' number-sections: true
#' ---
#'
#' Scores every map of the crossing and of the tools as shipped with the validation metrics of
#' `evoland.plus` and `evolandexp` (`?score_runs`), and the ensembles, the potentials and the
#' uniform forecast as probabilistic forecasts (`?score_ensembles`). Reads the database, into which
#' `050-compare.r` imported all maps, and `results/`, and writes there:
#'
#' | file | content |
#' | --- | --- |
#' | `metrics-per-run.csv` | one row per map: the metrics, and the share of its change in the top 5 % of its estimator's potentials (`top5_potential`), next to the shares of an unbiased sampler of the potentials (`top5_expected`) and of the observed change (`top5_observed`) |
#' | `metrics-forecast.csv` | one row per forecast: TOC AUC, (fair) Brier score and skill |
#' | `metrics-variance-shares.csv` | variance of each metric by estimator and allocator |
#' | `toc.csv` | TOC curves of the forecasts for any change |

#| label: setup
#| output: false
library(evoland.plus)
library(evolandexp)
source("2026-09-model-comparison/common.r")
read_result <- \(file) arrow::read_parquet(file.path(RESULTS_DIR, file)) |> as.data.table()
write_result <- \(x, file) fwrite(x, file.path(RESULTS_DIR, file))

db <- evoland_db$new(path = DB_PATH)
cells <- read_result("cells.parquet")
changes <- read_result("changes.parquet")
potentials <- read_result("potentials.parquet")
runs <- fread(file.path(RESULTS_DIR, "runs.csv"))
viable <- fread(file.path(RESULTS_DIR, "viable.csv"))

anterior <- cells[["anterior"]]
observed <- cells[["observed"]]
is_eligible <- anterior %in% viable[["from"]]
simulated_maps <- \(ids) lapply(ids, simulated_map, changes = changes, cells = cells)

#' # Single maps

#| label: per-run
setindex(changes, id_run)
grid <- vm_grid(cells[["id_coord"]], cells[["row"]], cells[["col"]])
fuzzy_scores <-
  with(runs, split(id_run, cut(seq_along(id_run), N_WORKERS * 4L, labels = FALSE))) |>
  parallel::mclapply(
    \(ids) {
      score_maps(
        grid,
        anterior,
        observed,
        simulated_maps(ids),
        viable,
        length(LULC_CLASSES)
      )
    },
    mc.cores = N_WORKERS
  ) |>
  rbindlist()
scores <-
  local({
    mirai::daemons(N_WORKERS)
    on.exit(mirai::daemons(0))
    score_runs(db, runs[["id_run"]], ID_RUN_OBSERVED)
  }) |>
  cbind(fuzzy_scores)

#' # Concentration on the potentials
#'
#' By the percentile of the changed cells' potential among the cells that could make the same
#' transition (`?transition_percentiles`). CLUinPy and lulcc as shipped have their own estimators,
#' which are not in `potentials.parquet`, and get no value.

#| label: concentration
percentiles <-
  cells[, .(id_coord, anterior)][
    potentials,
    on = "id_coord"
  ] |>
  transition_percentiles(by = c("id_run_parent", "anterior", "class"))
unbiased <- percentiles[,
  .(top5_expected = sum(p[percentile > 0.95]) / sum(p)),
  by = id_run_parent
]
observed_change <- percentiles[
  cells[anterior != observed, .(id_coord, class = observed)],
  on = .(id_coord, class),
  nomatch = NULL
][,
  .(top5_observed = mean(percentile > 0.95)),
  by = id_run_parent
]
simulated_change <- percentiles[
  changes[runs, on = "id_run", .(id_run, id_run_parent, id_coord, class = simulated)],
  on = .(id_run_parent, id_coord, class),
  nomatch = NULL
][,
  .(top5_potential = mean(percentile > 0.95)),
  by = id_run
]

per_run <-
  runs[scores, on = "id_run"] |>
  merge(observed_change, by = "id_run_parent", all.x = TRUE, sort = FALSE) |>
  merge(unbiased, by = "id_run_parent", all.x = TRUE, sort = FALSE) |>
  merge(simulated_change, by = "id_run", all.x = TRUE, sort = FALSE)
write_result(per_run, "metrics-per-run.csv")

#| label: per-run-summary
per_run[,
  lapply(.SD, mean),
  by = ensemble,
  .SDcols = c(
    "figure_of_merit",
    "ksim",
    "ktransloc",
    "fks_r4",
    "similarity_of_differences",
    "allocation_disagreement",
    "auc_transition",
    "brier",
    "top5_potential",
    "top5_expected"
  )
] |>
  knitr::kable(digits = 3)

#' # Variance decomposition by metric
#'
#' Over the crossing of the estimators with the stochastic allocators, as `050-compare.r` does for
#' the figure of merit.

#| label: anova
ANOVA_METRICS <- c(
  "figure_of_merit",
  "ksim",
  "fks_r2",
  "fks_r4",
  "similarity_of_differences",
  "allocation_disagreement",
  "auc_transition",
  "brier"
)
stochastic <- per_run[as_shipped == FALSE & !allocator %in% c("greedy", "ordered")]
shares <-
  setNames(nm = ANOVA_METRICS) |>
  lapply(\(metric) variance_shares(stochastic, metric)[, .(component, share)]) |>
  rbindlist(idcol = "metric")
write_result(shares, "metrics-variance-shares.csv")
dcast(shares, metric ~ component, value.var = "share") |>
  knitr::kable(digits = 3)

#' # Probabilistic forecasts

#| label: forecasts
ensemble_ids <- with(runs, split(id_run, ensemble))
uniform <-
  observed_transitions(cells)[
    viable,
    on = c(id_lulc_anterior = "from", id_lulc_posterior = "to"),
    nomatch = NULL
  ] |>
  uniform_forecast(cells, rates = _)
frequencies <- ensemble_frequencies(
  db,
  ensemble_ids,
  ID_RUN_OBSERVED,
  cells[["id_coord"]],
  length(LULC_CLASSES)
)
forecasts <-
  c(
    split(potentials, by = "id_run_parent")[ESTIMATORS[, as.character(id_run)]] |>
      setNames(ESTIMATORS[, paste(label, "potentials")]),
    list(`uniform forecast` = uniform)
  ) |>
  lapply(probability_matrix, cells, LULC_CLASSES)
forecast_scores <-
  rbind(
    score_ensembles(
      db,
      ensemble_ids,
      frequencies,
      ID_RUN_OBSERVED,
      anterior,
      observed,
      viable
    )[,
      `:=`(
        kind = "ensemble",
        # single maps get no fair score
        n_members = fifelse(lengths(ensemble_ids) > 1L, lengths(ensemble_ids), NA)
      )
    ],
    score_forecasts(forecasts, anterior, observed, viable, is_eligible)[,
      `:=`(
        kind = c(rep("potentials", nrow(ESTIMATORS)), "reference"),
        n_members = NA_integer_
      )
    ]
  ) |>
  _[
    unique(runs[, .(ensemble, estimator_label, allocator_label, as_shipped)]),
    on = c(forecast = "ensemble"),
    `:=`(
      estimator_label = i.estimator_label,
      allocator_label = i.allocator_label,
      as_shipped = i.as_shipped
    )
  ]
write_result(forecast_scores, "metrics-forecast.csv")
knitr::kable(forecast_scores[order(-brier_skill)], digits = 3)

toc_curves(c(frequencies, forecasts), anterior, observed, is_eligible) |>
  write_result("toc.csv")
