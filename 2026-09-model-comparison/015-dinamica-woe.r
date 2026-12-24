#' ---
#' title: "PIE benchmark: Dinamica EGO standalone (Weights of Evidence + Expander/Patcher)"
#' date: last-modified
#' number-sections: true
#' ---
#'
#' Runs three Dinamica EGO models (`015-dinamica-woe/`) through `DinamicaConsole`:
#'
#' 1. `calibrate.ego`: Weights of Evidence ranges and coefficients on 1985 → 1991, from the three
#'    factors and the distances to the other classes.
#' 2. `simulate.ego`: the probabilities for 1991 and their allocation by Expander and Patcher,
#'    i.e. Dinamica as shipped (runs 3701 ...), one map per realisation.
#' 3. `probabilities.ego`: the probabilities alone, which `020-potentials.r` hands to every
#'    allocator.
#'
#' Reads `data/`, the demand, and the viable transitions and patch parameters of `010` from
#' `outputs/`; writes to `outputs/maps/dinamica-native/`.

#| label: setup
#| output: false
source("2026-09-model-comparison/common.r")
reset_timings("dinamica-native")

EGO_SCRIPTS <- c("calibrate.ego", "probabilities.ego", "simulate.ego")
work_dir <- file.path(normalizePath(OUTPUTS_DIR), "dinamica-native-work")
maps_dir <- file.path(OUTPUTS_DIR, "maps", "dinamica-native")
unlink(work_dir, recursive = TRUE)
dir.create(work_dir, recursive = TRUE)
dir.create(maps_dir, recursive = TRUE, showWarnings = FALSE)
file.copy(
  c(
    file.path(DATA_DIR, c("lu_1985.tif", "lu_1991.tif", paste0("ef_00", 1:3, ".tif"))),
    file.path(PIE_DIR, "015-dinamica-woe", EGO_SCRIPTS)
  ),
  work_dir
)

# single-threaded, because the parallel CalcWOfEProbabilityMap of Dinamica 8.11.2 gives other
# probabilities from run to run
run_dinamica <- function(script) {
  evoland.plus:::exec_dinamica(
    file.path(work_dir, script),
    additional_args = c(
      "-disable-parallel-steps",
      "-processors=1",
      "-disable-parallel-functors",
      "-disable-parallel-map-load"
    )
  )
}
keep_output <- function(file, as = file) {
  file.copy(file.path(work_dir, file), file.path(maps_dir, as), overwrite = TRUE) |>
    invisible()
}

#' # Demand and patch parameters

#| label: tables
alloc_params_path <- file.path(OUTPUTS_DIR, "alloc_params_viable.csv")
if (!file.exists(alloc_params_path) && SCALE > 1L) {
  # tiling leaves the patch statistics unchanged
  alloc_params_path <- file.path(PIE_DIR, "outputs-k1", "alloc_params_viable.csv")
  message("No evoland calibration at this scale; using ", alloc_params_path)
}
alloc_params <- fread(alloc_params_path)
n_anterior <- fread(file.path(OUTPUTS_DIR, "demand_class_totals.csv"))[year == 1991]

tables <- list(
  trans_rates = alloc_params[
    fread(file.path(OUTPUTS_DIR, "demand_transitions_1991_1999.csv")),
    on = .(id_lulc_anterior, id_lulc_posterior),
    nomatch = NULL
  ][
    n_anterior,
    on = .(id_lulc_anterior = id_lulc),
    nomatch = NULL
  ][
    order(id_lulc_anterior, id_lulc_posterior),
    .(`From*` = id_lulc_anterior, `To*` = id_lulc_posterior, Rate = count / N)
  ],
  expansion_table = alloc_params[, .(
    `From*` = id_lulc_anterior,
    `To*` = id_lulc_posterior,
    Frac_expander = pmax(1e-6, pmin(1 - 1e-6, frac_expander))
  )],
  patcher_table = alloc_params[, .(
    `From*` = id_lulc_anterior,
    `To*` = id_lulc_posterior,
    Mean_Patch_Size = mean_patch_size,
    Patch_Size_Variance = patch_size_variance,
    Patch_Isometry = evoland.plus:::isometry_from_elongation(patch_elongation)
  )]
)
Map(\(x, name) fwrite(x, file.path(work_dir, paste0(name, ".csv"))), tables, names(tables)) |>
  invisible()
tables

#' # The models for this case
#'
#' The models list PIE's five transitions and bin PIE's factors, elevation in steps of 5 m and
#' slope of 1 degree. Transitions that are not viable are removed, and the drivers of the synthetic
#' landscape, which lie in [0, 1], binned in steps of 0.02.

#| label: adapt-models
PIE_TRANSITIONS <- c("1->2", "1->3", "2->3", "3->1", "3->2")
viable <- alloc_params[, paste0(id_lulc_anterior, "->", id_lulc_posterior)]

adapt_model <- function(ego) {
  # a block per transition, "1->2 [ ... ]," or without the comma for the last one
  for (transition in setdiff(PIE_TRANSITIONS, viable)) {
    ego <- gsub(sprintf("\\n *%s \\[[^]]*\\],?", transition), "", ego)
  }
  # the comma left over where the last block was removed
  ego <- gsub("\\],(\\n *\\];)", "]\\1", ego)
  ego <- gsub(
    paste0("[", toString(PIE_TRANSITIONS), "]"),
    paste0("[", toString(viable), "]"),
    ego,
    fixed = TRUE
  )
  if (DATASET == "synthetic") {
    ego <-
      gsub('"static_var/ef_001" 5 ', '"static_var/ef_001" 0.02 ', ego, fixed = TRUE) |>
      gsub('"static_var/ef_002" 1 ', '"static_var/ef_002" 0.02 ', x = _, fixed = TRUE)
  }
  ego
}
for (path in file.path(work_dir, EGO_SCRIPTS)) {
  readLines(path) |>
    paste(collapse = "\n") |>
    adapt_model() |>
    writeLines(path)
}

#' # Calibration

#| label: calibrate
timed("dinamica-native", "calibrate", run_dinamica("calibrate.ego")) |> invisible()
keep_output(c("weights.dcf", "ranges.dcf", "weights_report.csv", "weights_correlation.csv"))
weights_report <- fread(file.path(work_dir, "weights_report.csv"))
setnames(weights_report, \(name) gsub("[* ]", "", name))
weights_report[,
  .(
    n_ranges = .N,
    n_significant = sum(Significant),
    max_abs_weight = max(abs(Weight_Coefficient))
  ),
  by = .(Transition_From, Transition_To, Variable)
]

#' # Allocation and probabilities
#'
#' Dinamica draws a new random seed in every run.

#| label: simulate
#| output: false
for (i in seq_len(N_REALISATIONS)) {
  timed(
    "dinamica-native",
    "allocate",
    run_dinamica("simulate.ego"),
    note = paste0("realisation=", i)
  )
  keep_output("posterior.tif", as = sprintf("r%02d.tif", i))
}
# on their own, since Expander and Patcher deplete the probability maps in place
run_dinamica("probabilities.ego")
keep_output("probabilities.tif")

#| label: plot
#| fig-asp: 0.6
terra::plot(terra::rast(file.path(maps_dir, "probabilities.tif")))
terra::plot(terra::rast(file.path(maps_dir, "r01.tif")), col = LULC_COLORS)
