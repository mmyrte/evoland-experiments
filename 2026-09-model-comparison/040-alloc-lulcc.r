#' ---
#' title: "PIE benchmark: lulcc's CLUE-S and Ordered allocation of every estimator's surface"
#' date: last-modified
#' number-sections: true
#' ---
#'
#' Allocates the class totals of 1999 from the 1991 map in one step, with lulcc 1.0.4's CLUE-S
#' (Verburg et al. 2002) and Ordered model (Fuchs et al. 2013), in two modes:
#'
#' - crossing: on every estimator's class probabilities (`020-potentials.r`, through
#'   `?lulcc_fixed_models`), with only the viable conversions allowed;
#' - as shipped (runs 7401 ... and 7501 ...): on lulcc's own suitability models, one binomial GLM per
#'   class fitted on the 1991 map, with every conversion allowed.
#'
#' The parameters are those of lulcc's demo (`demo("gmd-paper", package = "lulcc")`, Moulds et al.
#' 2015). Writes one map per realisation below `outputs/maps/`, and `outputs/lulcc-unallocated.csv`
#' where lulcc left cells without a class.

#| label: setup
#| output: false
suppressPackageStartupMessages(library(lulcc))
library(evolandexp)
source("2026-09-model-comparison/common.r")
reset_timings("lulcc")
unallocated_path <- file.path(OUTPUTS_DIR, "lulcc-unallocated.csv")
unlink(unallocated_path)

# lulcc's time: 0 = 1991, 8 = 1999
TIME_STEPS <- c(0, 8)
lu <- lapply(file.path(DATA_DIR, c("lu_1991.tif", "lu_1999.tif")), raster::raster) |>
  raster::stack() |>
  setNames(c("lu_1991", "lu_1999"))
obs <- ObsLulcRasterStack(
  x = lu,
  pattern = "lu",
  categories = c(1, 2, 3),
  labels = c("Forest", "Built", "Other"),
  t = TIME_STEPS
)
obs
crossTabulate(obs, times = TIME_STEPS)
study_cells <- which(!is.na(raster::values(obs[[1]])))

#' # Demand and allocation rules

#| label: demand
# rows are time steps, columns classes
demand <-
  fread(file.path(OUTPUTS_DIR, "demand_class_totals.csv"))[year %in% c(1991, 1999)] |>
  dcast(year ~ id_lulc, value.var = "N") |>
  _[, !"year"] |>
  as.matrix()
stopifnot(
  "the class totals of both years must cover the same cells" = {
    all(rowSums(demand) == rowSums(demand)[1])
  },
  "the class totals of 1991 are not those of the map" = {
    all(demand[1, ] == total(obs)[["total"]][1, ])
  }
)
demand

# rows from, columns to
viable_rules <- diag(3)
viable_rules[
  fread(file.path(OUTPUTS_DIR, "alloc_params_viable.csv"))[,
    cbind(id_lulc_anterior, id_lulc_posterior)
  ]
] <- 1
viable_rules

#' # The two allocators

#| label: allocators
clues_model <- function(ef, models, rules) {
  CluesModel(
    obs = obs,
    ef = ef,
    models = models,
    time = TIME_STEPS,
    demand = demand,
    elas = c(0.2, 0.2, 0.2),
    rules = rules,
    params = list(
      jitter.f = 0.0002,
      scale.f = 0.000001,
      max.iter = 1000,
      max.diff = 50,
      ave.diff = 50
    )
  )
}
ordered_model <- function(ef, models, rules) {
  OrderedModel(
    obs = obs,
    ef = ef,
    models = models,
    time = TIME_STEPS,
    demand = demand,
    rules = rules,
    order = LULC_CLASSES[c("built", "forest", "other")]
  )
}

write_final_map <- function(model, dir, member) {
  file <- sprintf("r%02d.tif", member)
  final <- model@output[[raster::nlayers(model@output)]]
  # The stochastic Ordered model marks cells it could not place with -1. They keep their class.
  is_unallocated <- which(raster::values(final) == -1)
  if (length(is_unallocated)) {
    final[is_unallocated] <- lu[["lu_1991"]][is_unallocated]
    data.table(map = file.path(basename(dir), file), cells = length(is_unallocated)) |>
      fwrite(unallocated_path, append = file.exists(unallocated_path))
  }
  stopifnot(
    "allocation left cells without a class" = all(raster::values(final) %in% c(1, 2, 3, NA))
  )
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  raster::writeRaster(
    final,
    file.path(dir, file),
    datatype = "INT1U",
    NAflag = 255,
    overwrite = TRUE
  )
}

# one realisation per seed; `...` goes to lulcc's allocate()
allocate_members <- function(model, stage, seeds, dir, note, ...) {
  for (i in seq_along(seeds)) {
    set.seed(seeds[i])
    timed(
      "lulcc",
      stage,
      allocate(model, ...),
      note = paste0(note, " realisation=", i)
    ) |>
      write_final_map(dir, i)
  }
}

#' # The crossing: every estimator's class probabilities
#'
#' Ordered runs without its stochastic mode here: on class probabilities of a few per cent for any
#' change, it leaves cells without a class.

#| label: crossing
#| output: false
members <- crossing_members()
# the models need a few cells to be fitted on, before their coefficients are replaced
sample_cells <- study_cells[seq(1, length(study_cells), by = 50)]

allocate_estimator <- function(name) {
  prob <- raster::stack(file.path(OUTPUTS_DIR, "suitability", paste0(name, ".tif")))
  suitability <- lulcc_fixed_models(prob, obs, sample_cells)

  check_cells <- sample_cells[1:500]
  predicted <- predict(
    suitability[["models"]],
    newdata = as.data.frame(x = suitability[["ef"]], cells = check_cells)
  )
  stopifnot(
    "lulcc does not predict the estimator's probabilities" = {
      max(abs(predicted - raster::extract(prob, check_cells)[, 1:3])) < 1e-5
    }
  )

  seeds <- members[estimator == name] |> with(split(seed, allocator))
  note <- paste0("estimator=", name)
  clues_model(suitability[["ef"]], suitability[["models"]], viable_rules) |>
    allocate_members(
      "allocate_clues",
      seeds[["clue-s"]],
      external_maps_dir("clue-s", name),
      note
    )
  ordered_model(suitability[["ef"]], suitability[["models"]], viable_rules) |>
    allocate_members(
      "allocate_ordered",
      seeds[["ordered"]],
      external_maps_dir("ordered", name),
      note,
      stochastic = FALSE
    )
}
for (name in ESTIMATORS[["estimator"]]) {
  allocate_estimator(name)
}

#' # As shipped: lulcc's GLM suitability on the 1991 map
#'
#' The formulas are those of the demo, but the GLMs see every cell instead of a 10 % sample.

#| label: native-fit
factors <- raster::stack(file.path(DATA_DIR, paste0("ef_00", 1:3, ".tif"))) |>
  setNames(paste0("ef_00", 1:3)) |>
  ExpVarRasterList(pattern = "ef")
native_fit <- timed("lulcc", "fit_glm", {
  train_data <- getPredictiveModelInputData(obs = obs, ef = factors, cells = study_cells, t = 0)
  list(
    train_data = train_data,
    models = glmModels(
      formula = list(
        Built ~ ef_001 + ef_002 + ef_003,
        Forest ~ ef_001 + ef_002,
        Other ~ ef_001 + ef_002
      ),
      family = binomial,
      data = train_data,
      obs = obs
    )
  )
})
native_fit[["models"]]

#' Discrimination on the cells the GLMs were fitted on (lulcc's ROC tooling; in-sample):

#| label: native-roc
PredictionList(models = native_fit[["models"]], newdata = native_fit[["train_data"]]) |>
  PerformanceList(measure = "rch")

#| label: native-allocate
#| output: false
native_seeds <-
  NATIVE_PIPELINES[,
    .(seed = 10000L + id_run + offset + seq_len(n_members)),
    by = native
  ] |>
  with(split(seed, native))
all_rules <- matrix(1, nrow = 3, ncol = 3)
clues_model(factors, native_fit[["models"]], all_rules) |>
  allocate_members(
    "allocate_clues",
    native_seeds[["lulcc-clues"]],
    file.path(OUTPUTS_DIR, "maps", "lulcc-clues"),
    "as shipped"
  )
ordered_model(factors, native_fit[["models"]], all_rules) |>
  allocate_members(
    "allocate_ordered",
    native_seeds[["lulcc-ordered"]],
    file.path(OUTPUTS_DIR, "maps", "lulcc-ordered"),
    "as shipped",
    stochastic = TRUE
  )

#' # Transitions of the last realisations

#| label: result
crosstab_last <- function(dir) {
  last <- list.files(dir, pattern = "^r[0-9]+\\.tif$", full.names = TRUE) |> sort() |> tail(1)
  table(
    anterior = raster::values(lu[["lu_1991"]]),
    simulated = raster::values(raster::raster(last))
  )
}
maps_dirs <- c(
  outer(c("clue-s", "ordered"), ESTIMATORS[["estimator"]], external_maps_dir),
  file.path(OUTPUTS_DIR, "maps", c("lulcc-clues", "lulcc-ordered"))
)
lapply(setNames(maps_dirs, basename(maps_dirs)), crosstab_last)
