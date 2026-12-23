#' ---
#' title: "Which estimator closes the gap? Learners, feature sets, calibration periods"
#' date: last-modified
#' number-sections: true
#' ---
#'
#' Scores the transition potentials of seven learners on three feature sets against the true
#' probabilities of the synthetic process (`?synthetic_process`, `?score_against_truth`), for two
#' domain sizes, one or two calibration periods and three landscapes. Nothing is allocated.
#'
#' `share_of_attainable` is a configuration's skill over the uniform forecast, divided by the skill
#' of the true probabilities.
#'
#' Reads nothing. Writes `figures/learner-comparison.csv` and `.pdf`, and one database per case.
#' Learners whose package is missing are skipped with a message.

#| label: setup
#| output: false
library(evoland.plus)
library(evolandexp)
library(data.table)
library(ggplot2)
library(mlr3learners)

options(evoland.ducklake_db_append_warning = FALSE)

GRID_SIZES <- c(30L, 90L)
LANDSCAPE_SEEDS <- c(1337L, 2024L, 4711L)
CALIBRATION_PERIODS <- c(1L, 2L)
OUT_DIR <- "2026-09-paper-figures/figures"
dir.create(OUT_DIR, showWarnings = FALSE, recursive = TRUE)

#' # Learners

#| label: learners
LEARNERS <- list(
  featureless = \() mlr3::lrn("classif.featureless"),
  log_reg = \() mlr3::lrn("classif.log_reg"),
  cv_glmnet = \() mlr3::lrn("classif.cv_glmnet", alpha = 1),
  naive_bayes = \() mlr3::lrn("classif.naive_bayes"),
  ranger = \() mlr3::lrn("classif.ranger", num.trees = 200),
  ranger_large_leaves = \() mlr3::lrn("classif.ranger", num.trees = 500, min.node.size = 50),
  xgboost = \() {
    mlr3::lrn("classif.xgboost", nrounds = 200, eta = 0.05, max_depth = 3, subsample = 0.8)
  }
)
LEARNER_PACKAGES <- c(
  cv_glmnet = "glmnet",
  naive_bayes = "e1071",
  ranger = "ranger",
  ranger_large_leaves = "ranger",
  xgboost = "xgboost"
)
is_missing <- !vapply(LEARNER_PACKAGES, requireNamespace, logical(1), quietly = TRUE)
if (any(is_missing)) {
  message(
    "Skipping learners whose package is not installed: ",
    toString(names(LEARNER_PACKAGES)[is_missing])
  )
  LEARNERS <- LEARNERS[setdiff(names(LEARNERS), names(LEARNER_PACKAGES)[is_missing])]
}

#' # Predictors
#'
#' The process features are the terms of the generating logits. The other feature sets hold what a
#' modeler has: the drivers, a nuisance field and evoland's distance-band neighborhood counts.

#| label: predictors
DRIVERS <- c("accessibility", "site_quality", "random_nuisance")
PROCESS_FEATURES <- c(
  "accessibility",
  "site_quality",
  "share_forest_5x5",
  "share_arable_5x5",
  "share_urban_5x5",
  "site_quality_x_inaccessibility"
)
# learners see the predictors in this order
PRED_NAMES <- union(DRIVERS, PROCESS_FEATURES)

set_predictors <- function(db, drivers, anterior_maps) {
  declare_predictors(PRED_NAMES, db)
  static <- c(
    drivers,
    site_quality_x_inaccessibility = drivers[["site_quality"]] * (1 - drivers[["accessibility"]])
  )
  shares <- lapply(seq_along(anterior_maps), function(id_period) {
    list(share_forest_5x5 = 1, share_arable_5x5 = 2, share_urban_5x5 = 3) |>
      lapply(\(class) neighbor_share(anterior_maps[[id_period]], class)) |>
      predictor_rows(db, id_period)
  })
  db$pred_data_t <-
    rbindlist(c(list(predictor_rows(static, db)), shares)) |>
    as_pred_data_t()
  db$set_neighbors(max_distance = 1000, distance_breaks = c(0, 300, 1000), quiet = TRUE)
  db$generate_neighbor_predictors()
}

# the pairs of transition and predictor in each feature set
make_feature_sets <- function(db, viable) {
  id_of <- \(pred_names) db$pred_meta_t[match(pred_names, name), id_pred]
  available <- setdiff(db$pred_meta_t[["id_pred"]], id_of(setdiff(PROCESS_FEATURES, DRIVERS)))
  db$trans_preds_t <-
    CJ(id_run = 0L, id_pred = available, id_trans = viable[["id_trans"]]) |>
    as_trans_preds_t()
  top_4 <-
    mlr3filters::FilterImportance$new(learner = mlr3::lrn("classif.rpart")) |>
    db$get_pred_filter_score(filter = _) |>
    _[
      order(-importance),
      .(id_pred = head(id_pred, 4L)),
      by = id_trans
    ]
  list(
    `available, all` = CJ(id_trans = viable[["id_trans"]], id_pred = available),
    `available, rpart top 4` = top_4,
    `process features` = CJ(id_trans = viable[["id_trans"]], id_pred = id_of(PROCESS_FEATURES))
  )
}

#' # One case: domain size x landscape seed x calibration periods

#| label: case
fit_models <- function(db, id_run, learner) {
  models <- db$fit_full_models(learner = learner, id_run = id_run)
  is_failed <- vapply(models[["learner_full"]], is.null, logical(1))
  if (any(is_failed)) {
    stop("fit failed for id_trans ", toString(models[["id_trans"]][is_failed]), call. = FALSE)
  }
  db$trans_models_t <- models
}

run_case <- function(n_grid, landscape_seed, n_calib) {
  # the maps depend on the seed only, so both calibration settings share the target transition
  set.seed(landscape_seed)
  template <- synthetic_template(n_grid)
  drivers <- make_drivers(template)
  maps <-
    Reduce(
      \(map, step) step_process(map, drivers),
      1:3,
      init = make_landscape(template, drivers),
      accumulate = TRUE
    ) |>
    tail(n_calib + 2L)
  target <- length(maps)

  db <-
    glue::glue(
      "2026-09-paper-figures/learner-comparison-{n_grid}-{landscape_seed}-{n_calib}.evolanddb"
    ) |>
    create_synthetic_db(template, n_observed = target - 1L)
  lulc <- maps_to_long(maps, db)
  db$lulc_data_t <-
    lulc[id_period < target, .(id_run = 0L, id_coord, id_period, id_lulc)] |>
    as_lulc_data_t()
  set_predictors(db, drivers, anterior_maps = maps[-target])

  db$trans_meta_t <- create_trans_meta_t(
    db$trans_v(),
    min_cardinality_abs = 10,
    exclude_anterior = 4
  )
  viable <- viable_transitions(db)

  # demand: the observed target quantities of the viable transitions
  cells <- lulc[id_period == target - 1L, .(id_coord, anterior = id_lulc)][
    lulc[id_period == target, .(id_coord, observed = id_lulc)],
    on = "id_coord"
  ]
  rates <- observed_transitions(cells)
  db$trans_rates_t <-
    viable[
      rates,
      on = .(id_lulc_anterior, id_lulc_posterior),
      nomatch = NULL
    ][,
      .(id_run = 0L, id_period = target, id_trans, count, rate)
    ] |>
    as_trans_rates_t()

  # scored on all forest and arable cells, whichever transitions are viable
  truth <-
    true_probs(maps[[target - 1L]], drivers)[
      raster_cells(db, template),
      on = "cell",
      nomatch = NULL
    ]
  eligible <- cells[anterior %in% c(1L, 2L)]
  outcomes <- scored_outcomes(cells, eligible[["id_coord"]], truth)
  score <- \(p) with_persistence(p, eligible) |> score_against_truth(outcomes)

  feature_sets <- make_feature_sets(db, viable)
  configs <- CJ(feature_set = names(feature_sets), learner = names(LEARNERS))[, id_run := .I]
  id_run_oracle <- nrow(configs) + 1L
  rbind(
    data.table(id_run = 0L, parent_id_run = NA_integer_, description = "calibration base"),
    configs[, .(
      id_run,
      parent_id_run = 0L,
      description = paste(learner, feature_set, sep = " / ")
    )],
    data.table(
      id_run = id_run_oracle,
      parent_id_run = 0L,
      description = "oracle potentials, viable transitions"
    )
  ) |>
    as_runs_t() |>
    db$commit("runs_t", method = "overwrite")

  db$trans_pot_t <-
    truth[
      viable,
      on = .(id_lulc_anterior, class = id_lulc_posterior),
      .(id_run = id_run_oracle, id_trans, id_period_post = target, id_coord, value = q),
      nomatch = NULL
    ] |>
    as_trans_pot_t()
  references <-
    list(
      `truth, all four transitions` = truth[, .(id_coord, class, p = q)],
      `oracle, viable transitions` = db$adjusted_trans_pot_v(target, id_run = id_run_oracle) |>
        potentials_long(viable),
      `uniform forecast` = uniform_forecast(eligible, rates),
      persistence = truth[0, .(id_coord, class, p = q)]
    ) |>
    lapply(score) |>
    rbindlist(idcol = "learner") |>
    _[,
      `:=`(
        stage = fifelse(learner == "oracle, viable transitions", "adjusted", "reference"),
        feature_set = NA_character_,
        status = "ok",
        fit_seconds = NA_real_
      )
    ]

  # a run holds every candidate pair and marks its own as selected, so that it cannot inherit
  # the pairs of the base run
  candidates <- CJ(
    id_trans = viable[["id_trans"]],
    id_pred = rbindlist(feature_sets, use.names = TRUE)[, unique(id_pred)]
  )
  score_config <- function(id_run, learner, feature_set) {
    message(glue::glue(
      "n_grid={n_grid} seed={landscape_seed} n_calib={n_calib}: {learner} / {feature_set}"
    ))
    fit_seconds <- NA_real_
    scores <- tryCatch(
      {
        candidates[,
          .(id_run, id_pred, id_trans, is_selected = FALSE)
        ][
          feature_sets[[feature_set]],
          on = .(id_trans, id_pred),
          is_selected := TRUE
        ] |>
          as_trans_preds_t() |>
          db$commit("trans_preds_t", method = "upsert")
        set.seed(landscape_seed + id_run)
        fit_seconds <- system.time(
          fit_models(db, id_run, LEARNERS[[learner]]())
        )[["elapsed"]]
        db$predict_trans_pot(
          id_period_post = target,
          select_score = "no.crossval",
          select_maximize = TRUE,
          id_run = id_run
        )
        list(
          raw = db$fetch(
            "trans_pot_t",
            id_run = id_run,
            where = glue::glue("id_period_post = {target}")
          ),
          adjusted = db$adjusted_trans_pot_v(target, id_run = id_run)
        ) |>
          lapply(\(potentials) potentials_long(potentials, viable) |> score()) |>
          rbindlist(idcol = "stage") |>
          _[, status := "ok"]
      },
      error = \(e) data.table(stage = "adjusted", status = conditionMessage(e))
    )
    scores[, `:=`(learner = learner, feature_set = feature_set, fit_seconds = fit_seconds)]
  }
  scores <-
    do.call(Map, c(score_config, configs[, .(id_run, learner, feature_set)])) |>
    c(list(references)) |>
    rbindlist(use.names = TRUE, fill = TRUE)

  uniform <- references[learner == "uniform forecast"]
  attainable <- references[
    learner == "truth, all four transitions",
    1 - brier_expected / uniform[["brier_expected"]]
  ]
  scores[,
    `:=`(
      n_grid = n_grid,
      landscape_seed = landscape_seed,
      n_calib = n_calib,
      viable_transitions = viable[, paste0(id_lulc_anterior, "->", id_lulc_posterior)] |>
        toString(),
      skill_expected = 1 - brier_expected / uniform[["brier_expected"]],
      skill_realised = 1 - brier_realised / uniform[["brier_realised"]]
    )
  ][,
    share_of_attainable := skill_expected / attainable
  ][]
}

#' # All cases
#'
#' Each case has its own database, so they run in parallel, the largest domains first. The option
#' `learner_comparison.workers` overrides the number of workers.

#| label: run
#| output: false
cases <-
  CJ(
    n_grid = GRID_SIZES,
    landscape_seed = LANDSCAPE_SEEDS,
    n_calib = CALIBRATION_PERIODS
  ) |>
  setorder(-n_grid, landscape_seed, n_calib)
n_workers <- getOption(
  "learner_comparison.workers",
  max(1L, min(nrow(cases), parallel::detectCores() - 1L))
)
cl <- parallel::makeCluster(n_workers)
parallel::clusterCall(
  cl,
  function(wd, lib) {
    setwd(wd)
    .libPaths(lib)
    NULL
  },
  getwd(),
  .libPaths()
)
parallel::clusterEvalQ(cl, {
  suppressPackageStartupMessages({
    library(evoland.plus)
    library(evolandexp)
    library(data.table)
    library(mlr3learners)
  })
  # the workers are the parallelism
  setDTthreads(1L)
  options(evoland.ducklake_db_append_warning = FALSE)
  NULL
})
parallel::clusterExport(
  cl,
  c(
    "LEARNERS",
    "DRIVERS",
    "PROCESS_FEATURES",
    "PRED_NAMES",
    "set_predictors",
    "make_feature_sets",
    "fit_models",
    "run_case"
  )
)
results <-
  tryCatch(
    parallel::parLapplyLB(cl, split(cases, seq_len(nrow(cases))), \(case) do.call(run_case, case)),
    finally = parallel::stopCluster(cl)
  ) |>
  rbindlist(use.names = TRUE, fill = TRUE)
fwrite(results, file.path(OUT_DIR, "learner-comparison.csv"))

configurations <- results[!is.na(feature_set)]
if (configurations[, all(status != "ok")]) {
  stop("all configurations failed; first error: ", configurations[["status"]][1], call. = FALSE)
}

#' # Results
#'
#' Failed configurations, if any:

#| label: failures
results[
  status != "ok",
  .(n_grid, landscape_seed, n_calib, learner, feature_set, status)
] |>
  unique() |>
  knitr::kable()

#' Share of the attainable skill the adjusted potentials reach, mean over landscapes: 1 is as good
#' as the true probabilities, 0 no better than the uniform forecast.

#| label: summary
adjusted <- configurations[stage == "adjusted" & status == "ok"]
adjusted[,
  .(share = mean(share_of_attainable)),
  by = .(n_grid, n_calib, feature_set, learner)
] |>
  dcast(
    feature_set + learner ~ paste0(n_grid, "x", n_grid, ", ", n_calib, " period(s)"),
    value.var = "share"
  ) |>
  knitr::kable(digits = 2)

#' References, mean over landscapes:

#| label: references
results[
  is.na(feature_set) & learner != "uniform forecast",
  .(share = mean(share_of_attainable), skill = mean(skill_expected)),
  by = .(n_grid, n_calib, learner)
] |>
  knitr::kable(digits = 3)

#' Distance to the truth of the potentials before and after evoland adjusts them to the demand:

#| label: raw-vs-adjusted
configurations[
  status == "ok"
] |>
  dcast(
    n_grid + n_calib + feature_set + learner ~ stage,
    value.var = "distance_to_truth",
    fun.aggregate = mean
  ) |>
  knitr::kable(digits = 4)

#| label: plot
#| fig-width: 9
#| fig-height: 6
p <-
  ggplot(adjusted, aes(share_of_attainable, learner, colour = factor(n_calib))) +
  geom_vline(xintercept = c(0, 1), colour = "grey60", linewidth = 0.3) +
  geom_point(alpha = 0.5, position = position_dodge(width = 0.5)) +
  stat_summary(
    fun = mean,
    geom = "point",
    shape = 3,
    size = 3,
    position = position_dodge(width = 0.5)
  ) +
  facet_grid(feature_set ~ paste0(n_grid, " x ", n_grid)) +
  scale_colour_manual(
    values = c("1" = OKABE_ITO[["blue"]], "2" = OKABE_ITO[["vermilion"]]),
    name = "calibration periods"
  ) +
  labs(
    x = "share of attainable skill (adjusted potentials)",
    y = NULL,
    caption = "points: landscape seeds; crosses: mean"
  ) +
  theme_minimal(base_size = 10) +
  theme(legend.position = "bottom")
p
ggsave(file.path(OUT_DIR, "learner-comparison.pdf"), p, width = 9, height = 6)
