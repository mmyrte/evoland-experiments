#' ---
#' title: "Skill attribution: transition potentials or allocation?"
#' date: last-modified
#' number-sections: true
#' ---
#'
#' Crosses the source of the potentials (estimated by a random forest, or the true probabilities)
#' with the allocation (none, CLUMPY on single cells, CLUMPY with the estimated patches) on the
#' synthetic process (`?synthetic_process`), at two domain sizes, and scores each combination
#' against the true probabilities (`?score_against_truth`).
#'
#' Reads nothing. Writes `figures/skill-attribution.csv` and one database per domain size.

#| label: setup
#| output: false
library(evoland.plus)
library(evolandexp)
library(data.table)
library(mlr3learners)

GRID_SIZES <- c(30L, 90L)
N_MEMBERS <- 100L
SEED <- 1337L
ID_RUN_OBSERVED <- 99L
OUT_DIR <- "2026-09-paper-figures/figures"
dir.create(OUT_DIR, showWarnings = FALSE, recursive = TRUE)

#' # Calibration
#'
#' As in `010-fig2-ensembles.r`, but with the four most important predictors of each transition.

#| label: calibration
# returns the viable transitions; draws from the random number stream
calibrate <- function(db, drivers) {
  declare_predictors(names(drivers), db)
  db$pred_data_t <- predictor_rows(drivers, db) |> as_pred_data_t()
  db$set_neighbors(max_distance = 1000, distance_breaks = c(0, 300, 1000), quiet = TRUE)
  db$generate_neighbor_predictors()

  db$trans_meta_t <- create_trans_meta_t(
    db$trans_v(),
    min_cardinality_abs = 10,
    exclude_anterior = 4
  )
  db$set_full_trans_preds()
  db$trans_preds_t <-
    mlr3filters::FilterImportance$new(learner = mlr3::lrn("classif.rpart")) |>
    db$get_pred_filter_score(filter = _) |>
    _[,
      is_selected := frank(-importance, ties.method = "first") <= 4L,
      by = id_trans
    ]

  models <- db$fit_full_models(learner = mlr3::lrn("classif.ranger", num.trees = 200))
  db$trans_models_t <- models
  viable <- keep_modeled_transitions(db, models)
  db$alloc_params_t <- db$create_alloc_params_t()
  viable
}

#' # Runs
#'
#' One parent run per combination of potentials and allocator, with the ensemble members below it.

#| label: runs
groups <-
  CJ(
    potentials = c("estimated", "oracle"),
    allocator = c("uPAM (estimated patches)", "uSAM (single cells)")
  )[,
    id_parent := 10L * .I
  ]
members <- groups[,
  .(id_run = id_parent * 1000L + seq_len(N_MEMBERS)),
  by = .(id_parent, potentials, allocator)
]

register_runs <- function(db) {
  rbind(
    data.table(
      id_run = c(0L, ID_RUN_OBSERVED),
      parent_id_run = c(NA_integer_, 0L),
      description = c("calibration base", "observed period 3")
    ),
    groups[, .(
      id_run = id_parent,
      parent_id_run = 0L,
      description = paste(potentials, allocator, sep = " x ")
    )],
    # a member branches off its group at period 3, on the group's potentials and parameters
    members[, .(
      id_run,
      parent_id_run = id_parent,
      description = paste("member of", id_parent),
      rng_seed = SEED + id_run,
      id_period_eval_start = 3L
    )],
    fill = TRUE
  ) |>
    as_runs_t() |>
    db$commit("runs_t", method = "overwrite")
}

# the estimated potentials are predicted for the first group and copied to the others
predict_potentials <- function(db) {
  id_first <- groups[1, id_parent]
  db$predict_trans_pot(
    id_period_post = 3L,
    select_score = "no.crossval",
    select_maximize = TRUE,
    id_run = id_first
  )
  db$fetch("trans_pot_t", id_run = id_first, where = "id_period_post = 3")
}

assign_potentials <- function(db, raw) {
  for (group in split(groups[-1], by = "id_parent")) {
    db$trans_pot_t <-
      raw[[group[["potentials"]]]][,
        .(id_run = group[["id_parent"]], id_trans, id_period_post = 3L, id_coord, value)
      ] |>
      as_trans_pot_t()
  }
}

# single cells are patches of one cell
assign_single_cells <- function(db, alloc_params) {
  for (id_group in groups[startsWith(allocator, "uSAM"), id_parent]) {
    db$alloc_params_t <-
      copy(alloc_params)[,
        `:=`(id_run = id_group, mean_patch_size = 1, patch_size_variance = 0)
      ] |>
      as_alloc_params_t()
  }
}

#' # Scores

#| label: scores
score_ensembles <- function(simulated, outcomes) {
  simulated[,
    .(p = .N / N_MEMBERS),
    by = .(
      id_parent,
      potentials,
      stage = paste("ensemble,", allocator),
      id_coord,
      class = simulated
    )
  ][,
    score_against_truth(.SD, outcomes, N_MEMBERS),
    by = .(id_parent, potentials, stage),
    .SDcols = c("id_coord", "class", "p")
  ][,
    # taken from brier_score_v(), which has every member's map
    !"brier_realised"
  ]
}

figure_of_merit_range <- function(simulated, cells) {
  simulated[
    cells,
    on = "id_coord"
  ][,
    .(fom = figure_of_merit(anterior, observed, simulated)[["figure_of_merit"]]),
    by = .(potentials, allocator, id_run)
  ][,
    .(
      fom_median = median(fom),
      fom_q05 = quantile(fom, 0.05),
      fom_q95 = quantile(fom, 0.95)
    ),
    by = .(potentials, stage = paste("ensemble,", allocator))
  ]
}

#' # One experiment per domain size

#| label: experiment
run_experiment <- function(n_grid) {
  set.seed(SEED)
  template <- synthetic_template(n_grid)
  db <-
    glue::glue("2026-09-paper-figures/skill-attribution-{n_grid}.evolanddb") |>
    create_synthetic_db(template)

  drivers <- make_drivers(template)
  lulc_1 <- make_landscape(template, drivers)
  lulc_2 <- step_process(lulc_1, drivers)
  lulc_3 <- step_process(lulc_2, drivers)
  lulc <- maps_to_long(list(lulc_1, lulc_2, lulc_3), db)
  db$lulc_data_t <-
    lulc[id_period <= 2L, .(id_run = 0L, id_coord, id_period, id_lulc)] |>
    as_lulc_data_t()

  viable <- calibrate(db, drivers)

  # demand: the observed quantities 2 -> 3 of the viable transitions
  cells <- lulc[id_period == 2L, .(id_coord, anterior = id_lulc)][
    lulc[id_period == 3L, .(id_coord, observed = id_lulc)],
    on = "id_coord"
  ]
  rates <- viable[
    observed_transitions(cells),
    on = .(id_lulc_anterior, id_lulc_posterior),
    nomatch = NULL
  ]
  db$trans_rates_t <-
    rates[, .(id_run = 0L, id_period = 3L, id_trans, count, rate)] |>
    as_trans_rates_t()

  truth <- true_probs(lulc_2, drivers)[raster_cells(db, template), on = "cell", nomatch = NULL]

  register_runs(db)
  db$lulc_data_t <-
    lulc[id_period == 3L, .(id_run = ID_RUN_OBSERVED, id_coord, id_period, id_lulc)] |>
    as_lulc_data_t()

  raw <- list(
    estimated = predict_potentials(db),
    oracle = truth[
      viable,
      on = .(id_lulc_anterior, class = id_lulc_posterior),
      .(id_trans, id_coord, value = q),
      nomatch = NULL
    ]
  )
  alloc_params <- db$fetch("alloc_params_t", id_run = groups[1, id_parent])
  assign_potentials(db, raw)
  assign_single_cells(db, alloc_params)

  allocate(
    db,
    id_periods = 3L,
    allocator = alloc_clumpy_spec(avoid_aggregation = TRUE),
    select_score = "no.crossval",
    select_maximize = TRUE,
    id_run = members[["id_run"]],
    update_neighbors = FALSE
  )
  simulated <-
    db$fetch("lulc_data_t", where = "id_run > 1000 and id_period = 3")[,
      .(id_run, id_coord, simulated = id_lulc)
    ][
      members,
      on = "id_run"
    ]

  # scored on the cells whose class has a viable transition
  eligible <- cells[anterior %in% viable[["id_lulc_anterior"]]]
  outcomes <- scored_outcomes(cells, eligible[["id_coord"]], truth)

  forecasts <- list(
    `raw potentials` = lapply(raw, potentials_long, viable),
    `adjusted potentials` = groups[, .(id_parent = id_parent[1]), by = potentials][,
      setNames(id_parent, potentials)
    ] |>
      lapply(\(id) db$adjusted_trans_pot_v(3L, id_run = id) |> potentials_long(viable)),
    truth = list(`oracle, all four transitions` = truth[, .(id_coord, class, p = q)]),
    `uniform forecast` = list(none = uniform_forecast(eligible, rates)),
    persistence = list(none = truth[0, .(id_coord, class, p = q)])
  )
  potential_scores <-
    lapply(forecasts, function(by_source) {
      lapply(by_source, \(p) with_persistence(p, eligible) |> score_against_truth(outcomes)) |>
        rbindlist(idcol = "potentials")
    }) |>
    rbindlist(idcol = "stage")

  realised <- db$brier_score_v(
    id_period_anterior = 2L,
    id_period_post = 3L,
    id_run_reference = ID_RUN_OBSERVED,
    ensembles = split(members[["id_run"]], members[["id_parent"]])
  )[,
    .(id_parent = as.integer(ensemble), n_cells, brier_realised = brier_fair)
  ]
  stopifnot(
    "brier_score_v() scored other cells than score_against_truth()" = {
      realised[, all(n_cells == nrow(eligible))]
    }
  )
  ensemble_scores <- score_ensembles(simulated, outcomes)[
    realised[, .(id_parent, brier_realised)],
    on = "id_parent"
  ][,
    !"id_parent"
  ]

  scores <-
    rbind(potential_scores, ensemble_scores, use.names = TRUE)[,
      `:=`(
        n_grid = n_grid,
        skill_realised = 1 - brier_realised / brier_realised[stage == "uniform forecast"],
        skill_expected = 1 - brier_expected / brier_expected[stage == "uniform forecast"]
      )
    ]

  changed <- eligible[anterior != observed]
  context <- data.table(
    n_grid = n_grid,
    eligible_cells = nrow(eligible),
    observed_change = nrow(changed),
    unmodelled_change = changed[
      !viable,
      on = c(anterior = "id_lulc_anterior", observed = "id_lulc_posterior"),
      .N
    ],
    viable_transitions = viable[, paste0(id_lulc_anterior, "->", id_lulc_posterior)] |> toString(),
    mean_patch_size = round(alloc_params[["mean_patch_size"]], 2) |> toString()
  )
  list(
    scores = figure_of_merit_range(simulated, cells)[scores, on = .(potentials, stage)],
    context = context
  )
}

results <- lapply(GRID_SIZES, run_experiment)
scores <- lapply(results, `[[`, "scores") |> rbindlist(use.names = TRUE)
fwrite(scores, file.path(OUT_DIR, "skill-attribution.csv"))

#' # Results
#'
#' How much change there is to score, and how much of it the calibrated model cannot produce:

#| label: context
lapply(results, `[[`, "context") |> rbindlist() |> knitr::kable()

#' Scores over the cells that can change. `skill_*` is relative to the uniform forecast.

#| label: results
scores[
  order(n_grid, potentials, stage),
  .(
    n_grid,
    potentials,
    stage,
    distance_to_truth,
    brier_expected,
    skill_expected,
    brier_realised,
    skill_realised,
    fom_median,
    fom_q05,
    fom_q95
  )
] |>
  knitr::kable(digits = 4)

#' The estimation loss is the distance to the truth that the estimated potentials add over the
#' oracle ones, the allocation loss the distance an ensemble adds over the potentials it samples.

#| label: decomposition
adjusted <- scores[
  stage == "adjusted potentials",
  .(n_grid, potentials, d_potentials = distance_to_truth)
]
rbind(
  scores[
    stage == "truth",
    .(n_grid, component = "attainable skill of the truth", value = skill_expected)
  ],
  dcast(adjusted, n_grid ~ potentials, value.var = "d_potentials")[,
    .(n_grid, component = "estimation loss", value = estimated - oracle)
  ],
  scores[
    startsWith(stage, "ensemble")
  ][
    adjusted,
    on = .(n_grid, potentials),
    .(
      n_grid,
      component = paste("allocation loss:", potentials, sub("ensemble, ", "", stage)),
      value = distance_to_truth - d_potentials
    )
  ]
)[
  order(n_grid, component)
] |>
  knitr::kable(digits = 4)
