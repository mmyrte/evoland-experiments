#' Scores of Simulated Maps
#'
#' `score_runs()` gathers the single-map metrics of `evoland.plus` in one row per run: figure of merit
#' and accuracies ([evoland.plus::figure_of_merit_v()]), disagreement and Kappa Simulation
#' ([evoland.plus::lulc_agreement_v()]), the similarity of differences averaged over the
#' transitions with their observed change as weights ([evoland.plus::trans_similarity_v()]), and
#' the AUC of any change and the multiclass Brier score of the map as a hard forecast
#' ([evoland.plus::toc_auc_v()], [evoland.plus::brier_score_v()]). The last two are computed over
#' the cells that can change. All but the Brier score run in
#' parallel on the mirai daemons, if any are set.
#'
#' `score_maps()` adds those that `evoland.plus` does not have: [fuzzy_kappa_simulation()] with the
#' given radii, and the AUC per transition ([auc_transition()]).
#'
#' @param db The `evoland_db` with the observed and the simulated maps.
#' @param id_run Integer vector: the runs to score.
#' @param id_run_reference The run that holds the initial and the observed map.
#' @param id_period_anterior,id_period_post Periods of the initial and the final maps.
#' @param grid [vm_grid()] of the cells.
#' @param anterior,observed Integer vectors of class codes of the cells: the initial and the
#'   observed final map.
#' @param simulated List of integer vectors of class codes, one per simulated map.
#' @param viable data.table of the modeled transitions, columns `from` and `to`.
#' @param n_classes Largest class code.
#' @param fuzzy_radii Radii of the Fuzzy Kappa Simulation, in cells.
#' @return A data.table with one row per run or simulated map, in the order given.
#' @export
score_runs <- function(
  db,
  id_run,
  id_run_reference,
  id_period_anterior = 2L,
  id_period_post = 3L
) {
  in_batches_of <- \(n) split(id_run, ceiling(seq_along(id_run) / n))
  scores <-
    evoland.plus::map_evoland(
      in_batches_of(20),
      score_chunk,
      parent_db = db,
      id_period_anterior = id_period_anterior,
      id_period_post = id_period_post,
      id_run_reference = id_run_reference
    ) |>
    data.table::rbindlist()
  # not on the daemons: a call needs some 3 GB for 100,000 cells, however few the runs
  brier <- lapply(in_batches_of(50), function(id_run) {
    evoland.plus::brier_score_v(
      db,
      id_period_anterior = id_period_anterior,
      id_period_post = id_period_post,
      id_run_reference = id_run_reference,
      ensembles = stats::setNames(as.list(id_run), id_run)
    )
  }) |>
    data.table::rbindlist()
  scores[
    brier[, .(id_run = as.integer(ensemble), brier)],
    on = "id_run",
    brier := i.brier
  ]
  # outside of [ ], where id_run is the column
  in_order <- match(id_run, scores[["id_run"]])
  scores[in_order]
}

# at the top level, so that the daemons get the function without the database of its caller
score_chunk <- function(item, db, ...) {
  hard_forecasts <- stats::setNames(as.list(item), item)
  similarity <-
    evoland.plus::trans_similarity_v(db, ..., id_run_simulated = item)[
      !is.na(similarity),
      .(similarity_of_differences = sum(similarity * n_observed) / sum(n_observed)),
      by = id_run
    ]
  list(
    evoland.plus::figure_of_merit_v(db, ..., id_run_simulated = item)[,
      !"figure_of_merit_null"
    ],
    evoland.plus::lulc_agreement_v(db, ..., id_run_simulated = item),
    similarity,
    evoland.plus::toc_auc_v(db, ..., ensembles = hard_forecasts)[, .(
      id_run = as.integer(ensemble),
      auc_change = auc
    )]
  ) |>
    Reduce(f = \(x, y) merge(x, y, by = "id_run", all.x = TRUE))
}

#' @rdname score_runs
#' @export
score_maps <- function(
  grid,
  anterior,
  observed,
  simulated,
  viable,
  n_classes,
  fuzzy_radii = c(2, 4)
) {
  # everything that depends only on the observed map is computed once
  fuzzy_settings <-
    stats::setNames(fuzzy_radii, paste0("fks_r", fuzzy_radii)) |>
    lapply(fuzzy_weights) |>
    lapply(function(weights) {
      list(
        weights = weights,
        observed_memberships = fuzzy_memberships(grid, anterior, observed, n_classes, weights)
      )
    })

  score_map <- function(simulated) {
    fks <- lapply(fuzzy_settings, function(setting) {
      fuzzy_kappa_simulation(
        grid,
        anterior,
        observed,
        simulated,
        n_classes,
        setting[["weights"]],
        setting[["observed_memberships"]]
      )[["fks"]]
    })
    c(
      fks,
      auc_transition = auc_transition(
        anterior,
        observed,
        p = outer(simulated, seq_len(n_classes), "=="),
        viable
      )
    )
  }
  simulated |> lapply(score_map) |> data.table::rbindlist()
}
