# Settings shared by the numbered steps, and functions that depend on them; sourced, not rendered.

library(data.table)

# --- Environment variables --------------------------------------------------------------------

# "synthetic" runs the steps on the landscape of 000-synthetic-data.r instead of the PIE maps
DATASET <- Sys.getenv("PIE_DATASET", "pie")
stopifnot("PIE_DATASET must be pie or synthetic" = DATASET %in% c("pie", "synthetic"))
# k > 1 tiles the PIE grid k x k (080-scaling)
SCALE <- as.integer(Sys.getenv("PIE_SCALE", "1"))
N_REALISATIONS <- as.integer(Sys.getenv("PIE_N_REALISATIONS", "20"))
# forked workers of the steps that score many maps
N_WORKERS <- as.integer(Sys.getenv("PIE_WORKERS", parallel::detectCores()))

# --- Paths ------------------------------------------------------------------------------------

# every dataset and scale has its own files; an explicit PIE_SCALE=1 is a scaling run, too
PIE_DIR <- "2026-09-model-comparison"
local({
  dataset_suffix <- if (DATASET == "synthetic") "-synthetic" else ""
  scale_suffix <- if (nzchar(Sys.getenv("PIE_SCALE"))) paste0("-k", SCALE) else ""
  suffixed <- \(name, ext = "") {
    file.path(PIE_DIR, paste0(name, dataset_suffix, scale_suffix, ext))
  }
  FIGURES_DIR <<- file.path(PIE_DIR, paste0("figures", dataset_suffix))
  DATA_DIR <<- suffixed("data")
  OUTPUTS_DIR <<- suffixed("outputs")
  RESULTS_DIR <<- suffixed("results")
  DB_PATH <<- suffixed("pie", ".evolanddb")
})
dir.create(FIGURES_DIR, showWarnings = FALSE, recursive = TRUE)
dir.create(OUTPUTS_DIR, showWarnings = FALSE, recursive = TRUE)

# maps of an estimator x allocator pairing made outside the evoland database
external_maps_dir <- function(allocator, estimator) {
  file.path(OUTPUTS_DIR, "maps", paste0(allocator, "-", estimator))
}

# ends a step that belongs to one dataset only, also in a quarto render
only_for_dataset <- function(dataset) {
  if (DATASET != dataset) {
    message("skipped: this step is for PIE_DATASET=", dataset)
    if (isTRUE(getOption("knitr.in.progress"))) knitr::knit_exit() else quit(save = "no")
  }
}

# --- Classes and periods ----------------------------------------------------------------------

LULC_CLASSES <- c(forest = 1L, built = 2L, other = 3L)
LULC_COLORS <- data.frame(value = 1:3, color = c("#91B690", "#5D5D8C", "#EB9486"))

# evoland's periods; 1999 is held out
ID_PERIODS <- c("1985" = 1L, "1991" = 2L, "1999" = 3L)

# --- Runs -------------------------------------------------------------------------------------
#
# Every estimator writes its potentials into a run below run 0, from which every allocator reads
# them. A realisation is run `estimator id_run + allocator offset + member`, a child of the
# estimator's run.

# the observed 1999 map
ID_RUN_OBSERVED <- 1L

# PIE_ESTIMATORS restricts the estimators, e.g. to "log_reg" for the scaling runs
ESTIMATORS <- rowwiseDT(
  estimator=     , id_run= , label=                ,
  "log_reg"      ,   1000L , "logistic regression" ,
  "ranger"       ,   2000L , "random forest"       ,
  "woe"          ,   3000L , "Weights of Evidence" , # Dinamica EGO
  "naive_bayes"  ,   4000L , "naive Bayes"         ,
  "kde"          ,   5000L , "Bayes-eKDE" # clumpy
)[
  estimator %in%
    strsplit(Sys.getenv("PIE_ESTIMATORS", paste(estimator, collapse = ",")), ",")[[1]]
]

ALLOCATORS <- rowwiseDT(
  allocator=   , offset= , label=     , n_members=     ,
  "clumpy"     ,    100L , "CLUMPY"   , N_REALISATIONS ,
  "dinamica"   ,    200L , "Dinamica" , N_REALISATIONS ,
  "greedy"     ,    300L , "greedy"   , 1L             , # deterministic
  "clue-s"     ,    400L , "CLUE-S"   , N_REALISATIONS , # lulcc
  "ordered"    ,    500L , "Ordered"  , 1L             , # lulcc, deterministic in the crossing
  "clumondo"   ,    600L , "CLUMondo" , N_REALISATIONS # CLUinPy
)

# each tool as shipped, with its own estimator; a reference outside the crossing
NATIVE_PIPELINES <- rowwiseDT(
  native=           , id_run= , offset= , estimator_label=   , allocator_label=          ,
  "lulcc-clues"     ,   7000L ,    400L , "lulcc GLM"        , "CLUE-S"                  ,
  "lulcc-ordered"   ,   7000L ,    500L , "lulcc GLM"        , "Ordered"                 ,
  "cluinpy"         ,   8000L ,    600L , "CLUinPy logistic" , "CLUMondo"                ,
  "dinamica-native" ,   3000L ,    700L , "Dinamica WoE"     , "Dinamica (simulate.ego)"
)[,
  n_members := N_REALISATIONS
]

# one row per realisation of every estimator x allocator pairing, with its run id and seed
crossing_members <- function() {
  CJ(
    estimator = ESTIMATORS[["estimator"]],
    allocator = ALLOCATORS[["allocator"]],
    sorted = FALSE
  )[
    ESTIMATORS,
    on = "estimator",
    `:=`(id_run_parent = i.id_run, estimator_label = i.label)
  ][
    ALLOCATORS,
    on = "allocator",
    `:=`(offset = i.offset, n_members = i.n_members, allocator_label = i.label)
  ][,
    .(member = seq_len(n_members)),
    by = .(estimator, allocator, id_run_parent, offset, estimator_label, allocator_label)
  ][,
    id_run := id_run_parent + offset + member
  ][,
    seed := 10000L + id_run
  ][]
}

# Pairings an external allocator could not solve: no maps, so they are left out of the comparison.
not_converged_path <- function() file.path(RESULTS_DIR, "not-converged.csv")
not_converged <- function() {
  if (file.exists(not_converged_path())) {
    fread(not_converged_path())
  } else {
    data.table(estimator = character(), allocator = character())
  }
}

# the allocator a map is drawn with, also for the tools as shipped
allocator_key <- function(allocator_label) {
  sub(" (simulate.ego)", "", allocator_label, fixed = TRUE)
}

# Allocates all realisations of one of evoland's allocators in one call: each branches off its
# estimator's run at period 3 and is seeded from the runs table (010-evoland-calibrate.r).
# Returns the figure of merit per estimator.
allocate_crossing <- function(name, allocator) {
  db <- evoland.plus::evoland_db$new(path = DB_PATH)
  members <- crossing_members()[allocator == name]
  tool <- paste0("evoland-", name)
  reset_timings(tool)
  timed(
    tool,
    "allocate",
    evoland.plus::allocate(
      db,
      id_periods = 3L,
      allocator = allocator,
      select_score = "no.crossval",
      select_maximize = TRUE,
      id_run = members[["id_run"]]
    ),
    note = paste(nrow(members), "realisations")
  )
  evoland.plus::figure_of_merit_v(
    db,
    id_period_anterior = 2L,
    id_period_post = 3L,
    id_run_reference = ID_RUN_OBSERVED,
    id_run_simulated = members[["id_run"]]
  )[
    members[, .(id_run, estimator)],
    on = "id_run"
  ][,
    .(
      fom_mean = mean(figure_of_merit),
      fom_sd = sd(figure_of_merit),
      fom_null = mean(figure_of_merit_null)
    ),
    by = estimator
  ]
}

# Scales the potentials of each transition to its demanded `cells` while no cell's potentials sum
# to more than 1
scale_to_demand <- function(potentials, demand, tolerance = 0.01, max_iter = 1000L) {
  scaled <- as.data.table(potentials)[demand, on = "id_trans"]
  for (i in seq_len(max_iter)) {
    scaled[, value := value * cells / sum(value), by = id_trans]
    scaled[, value := value / pmax(1, sum(value)), by = id_coord]
    if (scaled[, abs(sum(value) - cells[1]), by = id_trans][, max(V1) < tolerance]) {
      return(scaled[, !"cells"])
    }
  }
  stop("the potentials cannot meet the demand", call. = FALSE)
}

# --- Benchmark data ---------------------------------------------------------------------------

read_lu <- function(year) terra::rast(file.path(DATA_DIR, paste0("lu_", year, ".tif")))

# Writes the land use maps and the explanatory factors as one GeoTIFF per layer, and the demand
# every tool gets: the observed 1991 -> 1999 transition counts and the class totals per year.
write_benchmark_data <- function(lu, ef) {
  dir.create(DATA_DIR, showWarnings = FALSE, recursive = TRUE)
  write_layers <- function(x, datatype, nodata) {
    terra::writeRaster(
      x,
      file.path(DATA_DIR, paste0(names(x), ".tif")),
      datatype = datatype,
      NAflag = nodata,
      overwrite = TRUE
    )
  }
  write_layers(lu, "INT1U", 255)
  write_layers(ef, "FLT4S", -9999)

  lu_values <- as.data.table(terra::values(lu)) |> stats::na.omit()
  lu_values[
    lu_1991 != lu_1999,
    .(count = .N),
    keyby = .(id_lulc_anterior = lu_1991, id_lulc_posterior = lu_1999)
  ] |>
    fwrite(file.path(OUTPUTS_DIR, "demand_transitions_1991_1999.csv"))
  melt(lu_values, measure.vars = names(lu), value.name = "id_lulc")[,
    .N,
    keyby = .(year = as.integer(sub("lu_", "", variable)), id_lulc)
  ] |>
    fwrite(file.path(OUTPUTS_DIR, "demand_class_totals.csv"))
}

crosstab_years <- function(lu, anterior, posterior) {
  table(
    anterior = terra::values(lu[[paste0("lu_", anterior)]], mat = FALSE),
    posterior = terra::values(lu[[paste0("lu_", posterior)]], mat = FALSE)
  )
}

# --- Timings ----------------------------------------------------------------------------------
#
# Wall time per stage, one CSV per tool, tabulated by 050-compare.r. A step calls
# reset_timings() first, so that a rerun replaces its earlier timings.

timings_path <- function(tool) file.path(OUTPUTS_DIR, paste0("timings-", tool, ".csv"))
reset_timings <- function(tool) unlink(timings_path(tool))
record_timing <- function(tool, stage, seconds, note = "") {
  path <- timings_path(tool)
  data.table(
    tool = tool,
    stage = stage,
    seconds = round(as.numeric(seconds), 2),
    note = note,
    host = Sys.info()[["nodename"]],
    timestamp = format(Sys.time(), "%Y-%m-%dT%H:%M:%S")
  ) |>
    fwrite(path, append = file.exists(path))
}

timed <- function(tool, stage, expr, note = "") {
  start <- Sys.time()
  out <- force(expr)
  record_timing(tool, stage, difftime(Sys.time(), start, units = "secs"), note)
  out
}
