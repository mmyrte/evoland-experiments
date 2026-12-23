#' ---
#' title: "Figure 2: ensembles vs. single maps"
#' date: last-modified
#' number-sections: true
#' ---
#'
#' A backcast on a synthetic landscape (`?synthetic_process`): calibrates a random forest on the
#' transition from period 1 to 2, allocates period 3 from the observed period 2 with six
#' stochastic allocators and rank-and-fill on the same potentials and quantities, and scores every
#' map against the observed period 3.
#'
#' Reads nothing. Writes `results/fig2/` (described in the last section), from which
#' `020-validation-metrics.r`, `020-verify-placement.r` and the `030-` steps continue without the
#' allocators.
#'
#' Needs Dinamica EGO, lulcc and the repository's uv environment (`?project_python`). Where
#' Dinamica EGO is not installed, `FIG2_REUSE_DINAMICA=true` imports its maps from the previous
#' render in `results/fig2/`.

#| label: setup
#| output: false
library(evoland.plus)
library(evolandexp)
library(data.table)
library(mlr3learners)

N_REALISATIONS <- 100L
N_GRID <- 90L # cells per side of the domain
N_WINDOW <- 30L # cells per side of the window shown in the figure
CLASSES <- 1:4
LAKE <- 4L
ID_RUN_OBSERVED <- 1000L
ID_RUN_DETERMINISTIC <- 9001L
RES_DIR <- "2026-09-paper-figures/results/fig2"
MAPS_DIR <- file.path(tempdir(), "fig2-allocator-maps")
dir.create(RES_DIR, recursive = TRUE, showWarnings = FALSE)

read_result <- \(file) arrow::read_parquet(file.path(RES_DIR, file)) |> as.data.table()

#' # Landscape
#'
#' Periods 1 and 2 are observed. Period 3 is flagged as extrapolated and kept in a run of its own,
#' so neither the calibration nor an allocator can read it.

#| label: landscape
#| fig-asp: 0.3
set.seed(1337)
template <- synthetic_template(N_GRID)
db <- create_synthetic_db("2026-09-paper-figures/fig2-ensembles.evolanddb", template)

drivers <- make_drivers(template)
lulc_1 <- make_landscape(template, drivers)
lulc_2 <- step_process(lulc_1, drivers)
lulc_3 <- step_process(lulc_2, drivers)
plot_synthetic_maps(list(lulc_1, lulc_2, lulc_3))

lulc <- maps_to_long(list(lulc_1, lulc_2, lulc_3), db)
lulc[, .N, keyby = .(id_period, id_lulc)]
db$lulc_data_t <-
  lulc[id_period <= 2L, .(id_run = 0L, id_coord, id_period, id_lulc)] |>
  as_lulc_data_t()

cells <- lulc[id_period == 2L, .(id_coord, anterior = id_lulc)][
  lulc[id_period == 3L, .(id_coord, observed = id_lulc)],
  on = "id_coord"
]

#' # Calibration on 1 -> 2

#| label: calibrate
declare_predictors(names(drivers), db)
db$pred_data_t <- predictor_rows(drivers, db) |> as_pred_data_t()
db$set_neighbors(max_distance = 1000, distance_breaks = c(0, 300, 1000), quiet = TRUE)
db$generate_neighbor_predictors()

db$trans_meta_t <- create_trans_meta_t(
  db$trans_v(),
  min_cardinality_abs = 10,
  exclude_anterior = LAKE
)
db$set_full_trans_preds()
trans_models <- db$fit_full_models(
  learner = mlr3::lrn("classif.ranger", num.trees = 500, min.node.size = 50)
)
db$trans_models_t <- trans_models
viable <- keep_modeled_transitions(db, trans_models)
viable

# single cells, since the process changes cells independently; only uPAM uses the estimates
alloc_params_estimated <- db$create_alloc_params_t()
alloc_params_estimated
alloc_params_single <-
  copy(alloc_params_estimated)[,
    `:=`(mean_patch_size = 1, patch_size_variance = 0)
  ] |>
  as_alloc_params_t()
db$alloc_params_t <- alloc_params_single

#' # Demand: observed quantities 2 -> 3

#| label: demand
observed_rates <- observed_transitions(cells)
rates <- viable[observed_rates, on = .(id_lulc_anterior, id_lulc_posterior), nomatch = NULL]
db$trans_rates_t <-
  rates[, .(id_run = 0L, id_period = 3L, id_trans, count, rate)] |>
  as_trans_rates_t()
rates

# change the model cannot produce, because its transition is not viable
unmodelled_change <- observed_rates[, sum(count)] - rates[, sum(count)]
unmodelled_change

#' # Runs
#'
#' Every realisation is a run below the calibration base and inherits its potentials.

#| label: runs
allocators <- rowwiseDT(
  allocator=     , offset= , seed_offset= ,
  "CLUMPY"       ,      0L ,        1000L ,
  "uPAM"         ,   5000L ,       15000L ,
  "uPAM merging" ,   6000L ,       16000L ,
  "Dinamica"     ,   2000L ,       12000L ,
  "CLUE-S"       ,   3000L ,       13000L ,
  "CLUMondo"     ,   4000L ,       14000L
)
members <- allocators[,
  .(member = seq_len(N_REALISATIONS)),
  by = .(allocator = factor(allocator, levels = allocator), offset, seed_offset)
][,
  .(id_run = offset + member, member, seed = seed_offset + member, allocator)
]
rbind(
  data.table(
    id_run = c(0L, ID_RUN_OBSERVED),
    parent_id_run = c(NA_integer_, 0L),
    description = c("calibration base", "observed period 3 (validation only)")
  ),
  members[, .(
    id_run,
    parent_id_run = 0L,
    description = paste(allocator, "realisation", member),
    # allocate() seeds a realisation from rng_seed and branches it off its parent at period 3
    rng_seed = seed,
    id_period_eval_start = 3L
  )],
  fill = TRUE
) |>
  as_runs_t() |>
  db$commit("runs_t", method = "overwrite")

db$lulc_data_t <-
  lulc[id_period == 3L, .(id_run = ID_RUN_OBSERVED, id_coord, id_period, id_lulc)] |>
  as_lulc_data_t()

#' # Allocators driven by evoland

#| label: allocate-functions
runs_of <- \(name) members[allocator == name, id_run]

allocate_runs <- function(name, allocator) {
  evoland.plus::allocate(
    db,
    id_periods = 3L,
    allocator = allocator,
    select_score = "no.crossval",
    select_maximize = TRUE,
    id_run = runs_of(name),
    update_neighbors = FALSE
  )
}

commit_simulated <- function(simulated) {
  simulated[, .(id_run, id_coord, id_period = 3L, id_lulc)] |>
    as_lulc_data_t() |>
    db$commit("lulc_data_t", method = "upsert")
}

#| label: allocate-clumpy
#| output: false
allocate_runs("CLUMPY", alloc_clumpy_spec(avoid_aggregation = TRUE))

#' uPAM allocates patches of the estimated size (1.0-1.1 cells on average). "uPAM" avoids that
#' patches of a transition touch, "uPAM merging" allows it.

#| label: allocate-upam
#| output: false
db$alloc_params_t <- alloc_params_estimated
allocate_runs("uPAM", alloc_clumpy_spec(avoid_aggregation = TRUE))
allocate_runs("uPAM merging", alloc_clumpy_spec(avoid_aggregation = FALSE))
db$alloc_params_t <- alloc_params_single

#' Dinamica EGO draws its own seed, so its realisations differ from render to render.

#| label: allocate-dinamica
#| output: false
import_previous_dinamica <- function() {
  previous <- read_result("cells.parquet")
  previous_runs <- fread(file.path(RES_DIR, "runs.csv"))[allocator == "Dinamica", id_run]
  stopifnot(
    "the previous Dinamica maps were allocated on another landscape" = {
      previous[cells, on = "id_coord", identical(as.integer(anterior), as.integer(i.anterior))]
    },
    "the previous render has other Dinamica runs" = setequal(previous_runs, runs_of("Dinamica"))
  )
  previous_changes <- read_result("changes.parquet")
  lapply(setNames(nm = previous_runs), \(run) {
    data.table(
      id_coord = previous[["id_coord"]],
      id_lulc = as.integer(simulated_map(run, previous_changes, previous))
    )
  }) |>
    rbindlist(idcol = "id_run") |>
    _[, id_run := as.integer(id_run)] |>
    commit_simulated()
}

dinamica_missing <- check_dinamica(quiet = TRUE)[["required"]]
is_dinamica_reused <- length(dinamica_missing) > 0L
if (!is_dinamica_reused) {
  allocate_runs("Dinamica", alloc_dinamica_spec())
} else if (tolower(Sys.getenv("FIG2_REUSE_DINAMICA")) %in% c("true", "1", "yes")) {
  import_previous_dinamica()
} else {
  stop(
    glue::glue(
      "Dinamica EGO cannot run: {toString(dinamica_missing)}; ",
      "set FIG2_REUSE_DINAMICA=true to reuse the Dinamica maps in {RES_DIR}"
    ),
    call. = FALSE
  )
}

#| label: dinamica-source
if (is_dinamica_reused) {
  cat("Dinamica EGO is not installed; its maps were imported from the previous render.\n")
}

#' # Allocators of class totals
#'
#' CLUE-S (lulcc) and CLUMondo (CLUinPy) allocate class totals instead of transitions. They get the
#' potentials as the probability of each class (`?class_probability_raster`), the observed class
#' totals of period 3 as demand, and only the viable transitions as allowed conversions.

#| label: class-probabilities
adjusted <- db$adjusted_trans_pot_v(3L, id_run = 0L)
potentials <- potentials_long(adjusted, viable)
class_probs <- class_probability_raster(potentials, cells, CLASSES, db$coords_minimal)
class_totals <- cells[, tabulate(observed, length(CLASSES))]
is_allowed <- diag(length(CLASSES))
is_allowed[as.matrix(viable[, .(id_lulc_anterior, id_lulc_posterior)])] <- 1

map_path <- function(allocator, member) {
  file.path(MAPS_DIR, tolower(allocator), sprintf("r%02d.tif", member))
}

#' The iteration parameters of CLUE-S are those of lulcc's demo, with the tolerances, which are
#' counts of cells, scaled to this domain.

#| label: allocate-clues
#| output: false
lulc_stack <- raster::stack(lapply(list(lulc_2, lulc_3), raster::raster))
names(lulc_stack) <- c("lu_2", "lu_3")
obs <- lulcc::ObsLulcRasterStack(
  x = lulc_stack,
  pattern = "lu",
  categories = CLASSES,
  labels = c("Forest", "Arable", "Urban", "Lake"),
  t = c(0, 1)
)
suitability <- lulcc_fixed_models(
  raster::stack(class_probs),
  obs,
  cells = which(!is.na(raster::values(obs[[1]])))
)
clues_model <- lulcc::CluesModel(
  obs = obs,
  ef = suitability[["ef"]],
  models = suitability[["models"]],
  time = c(0, 1),
  demand = rbind(lulcc::total(obs)[["total"]][1, ], class_totals),
  elas = c(0.2, 0.2, 0.2, 1),
  rules = is_allowed,
  params = list(
    jitter.f = 0.0002,
    scale.f = 0.000001,
    max.iter = 1000,
    max.diff = 5,
    ave.diff = 5
  )
)
dir.create(file.path(MAPS_DIR, "clue-s"), recursive = TRUE, showWarnings = FALSE)
members[
  allocator == "CLUE-S",
  {
    set.seed(seed)
    raster::writeRaster(
      lulcc::allocate(clues_model)@output[[2]],
      map_path("CLUE-S", member),
      datatype = "INT1U",
      overwrite = TRUE
    )
    NULL
  },
  by = member
]

#' CLUMondo cannot hold a fixed class at its demand, so the lake is left out as no data and keeps
#' its class on import.

#| label: allocate-clumondo
#| output: false
work_dir <- file.path(tempdir(), "fig2-cluinpy")
unlink(work_dir, recursive = TRUE)
dir.create(work_dir)
free_classes <- setdiff(CLASSES, LAKE)
without_lake <- \(x) terra::ifel(is.na(x) | lulc_2 == LAKE, -9999, x)
terra::writeRaster(
  without_lake(lulc_2 - 1),
  file.path(work_dir, "land.tif"),
  datatype = "INT2S",
  NAflag = -9999
)
terra::writeRaster(
  without_lake(class_probs[[free_classes]]),
  file.path(work_dir, "suit.tif"),
  datatype = "FLT4S",
  NAflag = -9999
)
fwrite(as.data.table(t(class_totals[free_classes])), file.path(work_dir, "demand.csv"))
fwrite(
  as.data.table(is_allowed[free_classes, free_classes]),
  file.path(work_dir, "allow.csv"),
  col.names = FALSE
)
fwrite(
  data.table(
    name = c("Forest", "Arable", "Urban"),
    conv_res = c(0.8, 0.6, 1),
    neigh_weight = c(0, 0, 0.3)
  ),
  file.path(work_dir, "params.csv")
)
processx::run(
  project_python(),
  c(
    "2026-09-paper-figures/010-fig2-ensembles/cluinpy_alloc.py",
    cluinpy_repo(),
    work_dir,
    N_REALISATIONS,
    allocators[allocator == "CLUMondo", seed_offset],
    file.path(MAPS_DIR, "clumondo")
  )
)

#| label: import
members[
  allocator %in% c("CLUE-S", "CLUMondo"),
  .(id_run, path = map_path(allocator, member))
] |>
  read_lulc_maps(db$coords_t, template) |>
  _[
    cells,
    on = "id_coord",
    id_lulc := fcoalesce(id_lulc, as.integer(i.anterior))
  ] |>
  commit_simulated()

#' # Rank-and-fill
#'
#' The deterministic comparator: transitions in the order of their potential, at most one per
#' cell, until each demand is met.

#| label: deterministic
rank_and_fill <- function(adjusted, rates) {
  candidates <- adjusted[
    rates,
    on = "id_trans",
    .(id_coord, id_trans, id_lulc_posterior, value)
  ][
    order(-value)
  ]
  cell <- candidates[, match(id_coord, unique(id_coord))]
  transition <- match(candidates[["id_trans"]], rates[["id_trans"]])
  remaining <- rates[["count"]]
  is_free <- rep(TRUE, max(cell))
  is_taken <- logical(nrow(candidates))
  for (i in seq_len(nrow(candidates))) {
    if (is_free[cell[i]] && remaining[transition[i]] > 0L) {
      is_taken[i] <- TRUE
      is_free[cell[i]] <- FALSE
      remaining[transition[i]] <- remaining[transition[i]] - 1L
    }
  }
  candidates[is_taken, .(id_coord, simulated = id_lulc_posterior)]
}
changes_deterministic <- rank_and_fill(adjusted, rates)
cells[, deterministic := anterior]
cells[changes_deterministic, on = "id_coord", deterministic := i.simulated]

#' # Figure of merit

#| label: fom
fom <- db$figure_of_merit_v(
  id_period_anterior = 2L,
  id_period_post = 3L,
  id_run_reference = ID_RUN_OBSERVED,
  id_run_simulated = members[["id_run"]]
)[
  members[, .(id_run, allocator)],
  on = "id_run"
]
fom_null <- mean(fom[["figure_of_merit_null"]])

# of the expected counts: a ratio of means, not a mean of ratios
fom_ensemble <- fom[,
  lapply(.SD, mean),
  by = allocator,
  .SDcols = c("hits", "wrong_hits", "misses", "false_alarms")
][,
  figure_of_merit := hits / (hits + wrong_hits + misses + false_alarms)
]
fom_deterministic <- cells[, figure_of_merit(anterior, observed, deterministic)]

fom[,
  .(
    fom_median = median(figure_of_merit),
    fom_q05 = quantile(figure_of_merit, 0.05),
    fom_q95 = quantile(figure_of_merit, 0.95)
  ),
  by = allocator
][
  fom_ensemble[, .(allocator, fom_ensemble = figure_of_merit)],
  on = "allocator"
][,
  `:=`(
    fom_deterministic = fom_deterministic[["figure_of_merit"]],
    fom_random_null = fom_null
  )
] |>
  knitr::kable(digits = 3)

#' # Brier score
#'
#' Multiclass, over the cells that can change. Runs in the database (ensembles, with the fair
#' correction, and single realisations) are scored by evoland's `brier_score_v()`, the other
#' forecasts by `score_against_truth()`. Skill is relative to the uniform forecast.

#| label: brier
truth <- true_probs(lulc_2, drivers)[raster_cells(db, template), on = "cell", nomatch = NULL]
eligible <- cells[anterior %in% viable[["id_lulc_anterior"]]]
outcomes <- scored_outcomes(cells, eligible[["id_coord"]], truth)

brier_of_runs <- function(ensembles) {
  scores <- db$brier_score_v(
    id_period_anterior = 2L,
    id_period_post = 3L,
    id_run_reference = ID_RUN_OBSERVED,
    ensembles = ensembles
  )
  stopifnot(
    "brier_score_v() scored other cells than score_against_truth()" = {
      all(scores[["n_cells"]] == nrow(eligible))
    }
  )
  scores
}
brier_ensembles <- with(members, split(id_run, allocator)) |> brier_of_runs()
brier_single <- with(members, split(id_run, id_run)) |> brier_of_runs()

brier_of_forecasts <- function(forecasts) {
  lapply(forecasts, \(p) score_against_truth(p, outcomes)) |>
    rbindlist(idcol = "forecast") |>
    _[, .(forecast, brier = brier_realised)]
}

scores <-
  rbind(
    brier_ensembles[, .(
      learner = ensemble,
      forecast = "ensemble frequency (fair)",
      brier = brier_fair
    )],
    brier_single[, id_run := as.integer(ensemble)][
      members[, .(id_run, allocator)],
      on = "id_run"
    ][,
      .(forecast = "single realisation (median)", brier = median(brier)),
      by = .(learner = allocator)
    ],
    cbind(
      learner = "random forest",
      brier_of_forecasts(list(
        `adjusted potentials` = with_persistence(potentials, eligible),
        deterministic = cells[, .(id_coord, class = deterministic, p = 1)]
      ))
    ),
    cbind(
      learner = "reference",
      brier_of_forecasts(list(
        `true probabilities` = with_persistence(truth[, .(id_coord, class, p = q)], eligible),
        `uniform forecast` = uniform_forecast(eligible, rates) |> with_persistence(eligible),
        persistence = cells[, .(id_coord, class = anterior, p = 1)]
      ))
    )
  )[,
    skill := 1 - brier / brier[forecast == "uniform forecast"]
  ][
    order(match(learner, c(allocators[["allocator"]], "random forest", "reference")))
  ]
knitr::kable(scores, digits = 4)
stopifnot(
  "the uniform forecast differs from the reference of brier_score_v()" = {
    # which includes the transitions that are not viable
    unmodelled_change > 0 ||
      scores[
        forecast == "uniform forecast",
        isTRUE(all.equal(rep(brier, nrow(brier_ensembles)), brier_ensembles[["brier_reference"]]))
      ]
  }
)

#' # Where change is placed
#'
#' For every changed cell, the percentile of its true probability among the cells that could make
#' the same transition (`?transition_percentiles`), and the distribution of these percentiles for
#' the observed change and each allocator.

#| label: placement
changes <-
  db$fetch(
    "lulc_data_t",
    where = db$interpolate_sql("id_run in ({members$id_run*}) and id_period = 3")
  )[
    cells,
    on = "id_coord"
  ][
    id_lulc != anterior,
    .(id_run, id_coord, simulated = id_lulc)
  ] |>
  rbind(
    changes_deterministic[, .(id_run = ID_RUN_DETERMINISTIC, id_coord, simulated)]
  ) |>
  setkey(id_run, id_coord)

percentiles <-
  truth[, .(id_coord, anterior = id_lulc_anterior, class, p = q)] |>
  transition_percentiles()
percentiles_of_change <- rbind(
  cells[
    anterior != observed,
    .(what = "observed change", id_run = ID_RUN_OBSERVED, id_coord, class = observed)
  ],
  changes[
    members[, .(id_run, allocator)],
    on = "id_run",
    .(what = as.character(allocator), id_run, id_coord, class = simulated)
  ],
  changes[
    id_run == ID_RUN_DETERMINISTIC,
    .(what = "rank-and-fill", id_run, id_coord, class = simulated)
  ]
)[
  percentiles,
  on = .(id_coord, class),
  percentile := i.percentile
][
  !is.na(percentile)
]

# curves and shares per map, then over the realisations of each allocator
grid <- seq(0, 1, by = 0.005)
cdf <- percentiles_of_change[,
  .(x = grid, cdf = stats::ecdf(percentile)(grid)),
  by = .(what, id_run)
][,
  .(lo = quantile(cdf, 0.05), med = median(cdf), hi = quantile(cdf, 0.95)),
  by = .(what, x)
][
  !what %in% allocators[["allocator"]],
  `:=`(lo = NA_real_, hi = NA_real_)
]
bias <- percentiles_of_change[,
  .(share = mean(percentile > 0.95), median = median(percentile)),
  by = .(what, id_run)
][,
  .(share_in_top_5_pct = median(share), median_percentile = median(median)),
  by = what
][, .(
  changed_cells = fcase(
    what == "observed change" , "observed"      ,
    what == "rank-and-fill"   , "deterministic" ,
    default = "realisations (median)"
  ),
  allocator = fifelse(what == "observed change", NA_character_, what),
  share_in_top_5_pct,
  median_percentile
)]
knitr::kable(bias, digits = 3)

#' # Results written
#'
#' | file | content |
#' | --- | --- |
#' | `cells.parquet` | one row per cell: `id_coord`, center `x`, `y`, grid `row`, `col`, classes in period 2 (`anterior`) and 3 (`observed`), `block` (in the window shown) |
#' | `runs.csv` | every simulated map: `id_run`, `allocator`, `member`, `seed`; rank-and-fill is run 9001 |
#' | `changes.parquet` | the simulated maps, sparse: `id_run`, `id_coord`, `simulated` for the cells whose class differs from period 2 |
#' | `potentials.parquet` | the adjusted potentials: `id_coord`, posterior `class`, `p` |
#' | `truth.parquet` | the true transition probabilities: `id_coord`, `id_lulc_anterior`, `class`, `q` |
#' | `viable.csv` | the modeled transitions, `from`, `to` |
#' | `fom.csv`, `fom-ensemble.csv`, `fom-deterministic.csv` | figure of merit per run, per allocator from the mean counts, and of rank-and-fill |
#' | `brier.csv` | the Brier scores and skills above |
#' | `bias.csv`, `cdf.csv` | placement of change: shares in the top 5 %, and the curves (median, 5 % and 95 % of the realisations) |
#' | `scalars.csv` | `n_realisations`, `n_window`, `fom_null`, `unmodelled_change`, `dinamica_maps` (`allocated` or `reused`) |

#| label: write-results
coords <- db$coords_t[, .(id_coord, x = lon, y = lat)][,
  c("row", "col") := grid_position(x, y, resolution = 100)
][,
  block_id := paste((x - min(x)) %/% (100 * N_WINDOW), (y - min(y)) %/% (100 * N_WINDOW))
]
# the window with the most observed change
shown_block <- coords[
  cells[anterior != observed],
  on = "id_coord"
][,
  .N,
  by = block_id
][
  which.max(N),
  block_id
]

write_result <- \(x, file) fwrite(x, file.path(RES_DIR, file))
write_result_parquet <- \(x, file) arrow::write_parquet(x, file.path(RES_DIR, file))

coords[
  cells,
  on = "id_coord",
  .(id_coord, x, y, row, col, anterior, observed, block = block_id == shown_block)
] |>
  write_result_parquet("cells.parquet")
rbind(
  members[, .(id_run, allocator, member, seed)],
  data.table(
    id_run = ID_RUN_DETERMINISTIC,
    allocator = "rank-and-fill",
    member = 1L,
    seed = NA_integer_
  )
) |>
  write_result("runs.csv")
write_result_parquet(changes, "changes.parquet")
write_result_parquet(potentials, "potentials.parquet")
write_result_parquet(truth[, .(id_coord, id_lulc_anterior, class, q)], "truth.parquet")
write_result(viable[, .(from = id_lulc_anterior, to = id_lulc_posterior)], "viable.csv")
fom[, .(
  id_run,
  allocator,
  hits,
  wrong_hits,
  misses,
  false_alarms,
  figure_of_merit,
  figure_of_merit_null
)] |>
  write_result("fom.csv")
write_result(fom_ensemble, "fom-ensemble.csv")
write_result(
  fom_deterministic[, .(allocator = "rank-and-fill", figure_of_merit)],
  "fom-deterministic.csv"
)
write_result(scores, "brier.csv")
write_result(bias, "bias.csv")
write_result(cdf, "cdf.csv")
write_result(
  data.table(
    n_realisations = N_REALISATIONS,
    n_window = N_WINDOW,
    fom_null,
    unmodelled_change,
    dinamica_maps = if (is_dinamica_reused) "reused" else "allocated"
  ),
  "scalars.csv"
)
