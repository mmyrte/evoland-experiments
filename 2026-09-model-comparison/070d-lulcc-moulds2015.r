#' ---
#' title: "PIE benchmark: reproducing Moulds et al. (2015)"
#' date: last-modified
#' ---
#'
#' A diagnostic outside the benchmark. Runs lulcc's demo of its GMD paper
#' (`demo("gmd-paper", package = "lulcc")`) with several seeds, as the paper fixes none: GLMs on a
#' 10 % sample of the 1985 map, demand interpolated in annual steps, CLUE-S and Ordered allocation
#' over 14 years. Prints the figures of merit at each resolution, which the paper shows only in its
#' Figs. 7 and 8, and writes them to `figures/moulds2015-reproduction.csv`.

#| label: setup
#| output: false
suppressPackageStartupMessages(library(lulcc))
source("2026-09-model-comparison/common.r")
data("pie", package = "lulcc")

SEEDS <- 1:5
# in cells; the paper's resolutions plus the native one
AGGREGATION_FACTORS <- c(1, 2^(1:8))

# the equivalent of the shipped PROJ string, which current versions of raster no longer recognize
# as the CRS of lulcc's own output
pie <- lapply(pie, \(layer) {
  raster::crs(layer) <- "EPSG:26986"
  layer
})

#| label: run
fit_demo <- function() {
  obs <- ObsLulcRasterStack(
    x = pie,
    pattern = "lu",
    categories = c(1, 2, 3),
    labels = c("Forest", "Built", "Other"),
    t = c(0, 6, 14)
  )
  ef <- ExpVarRasterList(x = pie, pattern = "ef")
  sampled <- partition(x = obs[[1]], size = 0.1, spatial = TRUE)
  models <- suppressWarnings(glmModels(
    formula = list(
      Built ~ ef_001 + ef_002 + ef_003,
      Forest ~ ef_001 + ef_002,
      Other ~ ef_001 + ef_002
    ),
    family = binomial,
    data = getPredictiveModelInputData(obs = obs, ef = ef, cells = sampled[["train"]]),
    obs = obs
  ))
  list(
    obs = obs,
    ef = ef,
    models = models,
    time = 0:14,
    demand = approxExtrapDemand(obs = obs, tout = 0:14)
  )
}

score_model <- function(model) {
  fom <-
    ThreeMapComparison(x = model, factors = AGGREGATION_FACTORS, timestep = 14) |>
    FigureOfMerit()
  data.table(
    factor = AGGREGATION_FACTORS,
    fom_forest_built = vapply(fom@transition, \(m) m[1, 2], numeric(1)),
    fom_overall = unlist(fom@overall)
  )
}

run_demo <- function(seed) {
  set.seed(seed)
  demo <- fit_demo()
  clues <-
    do.call(
      CluesModel,
      c(
        demo,
        list(
          elas = c(0.2, 0.2, 0.2),
          rules = matrix(1, nrow = 3, ncol = 3),
          params = list(
            jitter.f = 0.0002,
            scale.f = 0.000001,
            max.iter = 1000,
            max.diff = 50,
            ave.diff = 50
          )
        )
      )
    ) |>
    allocate()
  ordered <-
    do.call(OrderedModel, c(demo, list(order = c(2, 1, 3)))) |>
    allocate(stochastic = TRUE)
  lapply(list(`CLUE-S` = clues, Ordered = ordered), score_model) |>
    rbindlist(idcol = "model") |>
    _[, seed := seed]
}
scores <- lapply(SEEDS, run_demo) |> rbindlist()
fwrite(scores, file.path(FIGURES_DIR, "moulds2015-reproduction.csv"))

#| label: summary
scores[,
  .(
    fom_forest_built = mean(fom_forest_built),
    fom_forest_built_sd = sd(fom_forest_built),
    fom_overall = mean(fom_overall)
  ),
  by = .(model, factor)
]
