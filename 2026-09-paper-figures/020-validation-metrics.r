#' ---
#' title: "Fig. 2 case: validation metrics compared"
#' date: last-modified
#' ---
#'
#' Scores every map of `010-fig2-ensembles.r` with the validation metrics of `evoland.plus` and
#' `evolandexp` (`?score_runs`), and the ensembles, the potentials, the true probabilities and the
#' uniform forecast as probabilistic forecasts (`?score_ensembles`). Reads the database of that step
#' and `results/fig2/`, and writes there:
#'
#' | file | content |
#' | --- | --- |
#' | `metrics-per-run.csv` | one row per map: the metrics, and the share of its change in the top 5 % of the true probabilities (`top5_truth`) and of the potentials (`top5_potential`), among the cells that could make the same transition; run 0 is the observed map |
#' | `metrics-forecast.csv` | one row per forecast: TOC AUC, (fair) Brier score and skill |
#' | `toc.csv` | TOC curves of those forecasts for any change |

#| label: setup
#| output: false
library(data.table)
library(evoland.plus)
library(evolandexp)

RES_DIR <- "2026-09-paper-figures/results/fig2"
CLASSES <- 1:4
ID_RUN_OBSERVED <- 1000L
N_WORKERS <- min(4L, parallel::detectCores())
read_result <- \(file) arrow::read_parquet(file.path(RES_DIR, file)) |> as.data.table()

db <- evoland_db$new(path = "2026-09-paper-figures/fig2-ensembles.evolanddb", read_only = TRUE)
cells <- read_result("cells.parquet")
changes <- read_result("changes.parquet")
potentials <- read_result("potentials.parquet")
truth <- read_result("truth.parquet")[, .(id_coord, class, p = q)]
runs <- fread(file.path(RES_DIR, "runs.csv"))
viable <- fread(file.path(RES_DIR, "viable.csv"))

anterior <- cells[["anterior"]]
observed <- cells[["observed"]]
is_eligible <- anterior %in% viable[["from"]]
simulated <- lapply(
  runs[, setNames(id_run, id_run)],
  simulated_map,
  changes = changes,
  cells = cells
)

#' # Single maps

#| label: concentration
percentiles_in <- function(prob) {
  prob[
    cells[, .(id_coord, anterior)],
    on = "id_coord",
    nomatch = NULL
  ] |>
    transition_percentiles()
}
percentiles_truth <- percentiles_in(truth)
percentiles_potential <- percentiles_in(potentials)

changed <-
  rbind(
    changes[, .(id_run, id_coord, class = simulated)],
    cells[anterior != observed, .(id_run = 0L, id_coord, class = observed)]
  )[
    percentiles_truth,
    on = .(id_coord, class),
    in_top5_truth := i.percentile > 0.95
  ][
    percentiles_potential,
    on = .(id_coord, class),
    in_top5_potential := i.percentile > 0.95
  ][
    !is.na(in_top5_truth)
  ]
concentration <- changed[,
  .(
    top5_truth = mean(in_top5_truth),
    # the observed map was not allocated on the potentials
    top5_potential = if (id_run == 0L) NA_real_ else mean(in_top5_potential, na.rm = TRUE)
  ),
  by = id_run
]
concentration[id_run == 0L]

#| label: per-run
run_scores <- local({
  mirai::daemons(N_WORKERS)
  on.exit(mirai::daemons(0))
  score_runs(db, runs[["id_run"]], ID_RUN_OBSERVED)
})
per_run <-
  cbind(
    runs,
    run_scores[, !"id_run"],
    score_maps(
      vm_grid(cells[["id_coord"]], cells[["row"]], cells[["col"]]),
      anterior,
      observed,
      simulated,
      viable,
      length(CLASSES)
    ),
    # what an unbiased sampler of the potentials puts in their top 5 %
    top5_expected = percentiles_potential[, sum(p[percentile > 0.95]) / sum(p)]
  ) |>
  rbind(data.table(id_run = 0L, allocator = "observed"), fill = TRUE) |>
  _[
    concentration,
    on = "id_run",
    `:=`(top5_truth = i.top5_truth, top5_potential = i.top5_potential)
  ]
fwrite(per_run, file.path(RES_DIR, "metrics-per-run.csv"))

#| label: per-run-summary
per_run[
  allocator != "observed",
  lapply(.SD, median),
  by = allocator,
  .SDcols = c(
    "figure_of_merit",
    "ksim",
    "ktransloc",
    "fks_r2",
    "fks_r4",
    "similarity_of_differences",
    "allocation_disagreement",
    "auc_change",
    "auc_transition",
    "brier",
    "top5_truth"
  )
] |>
  knitr::kable(digits = 3)

#' # Probabilistic forecasts

#| label: forecasts
ensemble_ids <-
  runs[allocator != "rank-and-fill"] |>
  with(split(id_run, factor(allocator, levels = unique(allocator))))
uniform <-
  observed_transitions(cells)[
    viable,
    on = c(id_lulc_anterior = "from", id_lulc_posterior = "to"),
    nomatch = NULL
  ] |>
  uniform_forecast(cells, rates = _)

names(ensemble_ids) <- paste(names(ensemble_ids), "ensemble")
frequencies <- ensemble_frequencies(
  db,
  ensemble_ids,
  ID_RUN_OBSERVED,
  cells[["id_coord"]],
  length(CLASSES)
)
forecasts <-
  list(
    `adjusted potentials` = potentials,
    `true probabilities` = truth,
    `uniform forecast` = uniform
  ) |>
  lapply(probability_matrix, cells, CLASSES)
forecast_scores <- rbind(
  score_ensembles(
    db,
    ensemble_ids,
    frequencies,
    ID_RUN_OBSERVED,
    anterior,
    observed,
    viable
  ),
  score_forecasts(forecasts, anterior, observed, viable, is_eligible)
)
knitr::kable(forecast_scores, digits = 3)
fwrite(forecast_scores, file.path(RES_DIR, "metrics-forecast.csv"))

toc_curves(c(frequencies, forecasts), anterior, observed, is_eligible) |>
  fwrite(file.path(RES_DIR, "toc.csv"))
