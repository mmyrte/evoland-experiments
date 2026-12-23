#' ---
#' title: "PIE benchmark: CLUinPy's CLUMondo allocation of every estimator's surface"
#' date: last-modified
#' number-sections: true
#' ---
#'
#' Allocates the class totals of 1999 with [CLUinPy](https://github.com/nomisthomsen/CLUinPy), a
#' Python implementation of CLUMondo (van Asselen & Verburg 2013), through
#' `040-alloc-cluinpy/run_pie.py`, in two modes:
#'
#' - crossing: on every estimator's class probabilities (`020-potentials.r`), with only the viable
#'   conversions allowed;
#' - native: on CLUinPy's own suitability model, fitted on the 1991 map, with every conversion
#'   allowed (as shipped, runs 8601 ...).
#'
#' Needs the repository's uv environment (`?project_python`). Writes one map per realisation to
#' `outputs/maps/clumondo-<estimator>/` and `outputs/maps/cluinpy/`.

#| label: run
library(evolandexp)
source("2026-09-model-comparison/common.r")
reset_timings("cluinpy")

run_cluinpy <- function(n_members, mode, suitability, maps_dir, seed_base) {
  processx::run(
    project_python(),
    c(
      file.path(PIE_DIR, "040-alloc-cluinpy", "run_pie.py"),
      cluinpy_repo(),
      n_members,
      mode,
      suitability,
      maps_dir,
      # realisation i is seeded seed_base + i
      seed_base
    ),
    env = c("current", PYTHONPATH = cluinpy_pythonpath(cluinpy_repo()))
  )
}

crossing_members()[
  allocator == "clumondo",
  {
    run_cluinpy(
      .N,
      "crossing",
      file.path(OUTPUTS_DIR, "suitability", paste0(estimator, ".tif")),
      external_maps_dir("clumondo", estimator),
      seed[1] - 1L
    )
    NULL
  },
  by = estimator
]
native <- NATIVE_PIPELINES[native == "cluinpy"]
native_run <- run_cluinpy(
  native[["n_members"]],
  "native",
  "",
  file.path(OUTPUTS_DIR, "maps", "cluinpy"),
  10000L + native[["id_run"]] + native[["offset"]]
)
# the convergence of the last realisation
strsplit(native_run[["stdout"]], "\n")[[1]] |> tail(3)

#| label: result
#| fig-asp: 0.4
terra::plot(terra::rast(file.path(OUTPUTS_DIR, "maps", "cluinpy-suitability.tif")))
for (estimator in ESTIMATORS[["estimator"]]) {
  external_maps_dir("clumondo", estimator) |>
    file.path(sprintf("r%02d.tif", N_REALISATIONS)) |>
    terra::rast() |>
    terra::plot(col = LULC_COLORS, main = estimator)
}
