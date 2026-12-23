#' ---
#' title: "Verification: when is uPAM unbiased with respect to the potentials?"
#' date: last-modified
#' number-sections: true
#' ---
#'
#' Allocates one transition on a 100 x 100 grid with evoland's C++ CLUMPY backend
#' (`allocate_clumpy_cpp()`), on potentials that vary from cell to cell (white) and on potentials
#' that vary over about 15 cells (smooth), with uSAM, with single-cell uPAM, and with uPAM patches
#' of 4 and 9 cells with and without aggregation avoidance. Tests whether the change of the pooled
#' realisations follows the potentials (`?transition_percentiles`), cell by cell and on the
#' potentials averaged over a 7 x 7 window.
#'
#' Needs an evoland.plus source checkout (`?load_evoland_source`). Writes
#' `results/verification/upam-bias.csv` and `upam-bias-deciles.csv`.

#| label: setup
#| output: false
library(data.table)
library(evolandexp)
invisible(load_evoland_source())

OUT_DIR <- "2026-09-paper-figures/results/verification"
dir.create(OUT_DIR, recursive = TRUE, showWarnings = FALSE)

N_SIDE <- 100L
N_CELLS <- N_SIDE^2
N_MEMBERS <- 100L
N_NULL <- 200L
MEAN_RATE <- 0.03

#' # Potentials

#| label: potentials
# standardized Gaussian noise, smoothed with a kernel of standard deviation `length_scale` cells.
# The vectors are in row-major order, as allocate_clumpy_cpp() expects.
gaussian_field <- function(length_scale) {
  z <- matrix(stats::rnorm(N_CELLS), N_SIDE, N_SIDE)
  if (length_scale > 0) {
    r <- terra::rast(z)
    z <-
      terra::focal(
        r,
        terra::focalMat(r, length_scale, type = "Gauss"),
        fun = "sum",
        na.rm = TRUE
      ) |>
      terra::as.matrix(wide = TRUE)
  }
  as.vector(t((z - mean(z)) / sd(z)))
}
to_potential <- function(z) {
  p <- stats::plogis(-3.8 + 1.2 * z)
  p * MEAN_RATE / mean(p)
}
window_mean <- function(p) {
  matrix(p, N_SIDE, N_SIDE, byrow = TRUE) |>
    terra::rast() |>
    terra::focal(w = 7, fun = mean, na.rm = TRUE) |>
    terra::values(mat = FALSE)
}

set.seed(20261119)
potentials <- list(white = gaussian_field(0), smooth = gaussian_field(5)) |> lapply(to_potential)
vapply(potentials, \(p) c(mean = mean(p), max = max(p)), numeric(2))

#' # Where change is placed

#| label: test
allocate_clumpy <- function(
  p,
  method,
  area = 1,
  sd = 0,
  avoid_aggregation = FALSE,
  batch_size = 0L
) {
  allocate_clumpy_cpp(
    landscape = rep(1L, N_CELLS),
    nrow = N_SIDE,
    ncol = N_SIDE,
    transitions = data.table(
      id_trans = 1L,
      id_lulc_anterior = 1L,
      id_lulc_posterior = 2L,
      quota = as.integer(round(sum(p))),
      mean_patch_size = area,
      patch_size_variance = sd^2,
      patch_elongation = 0.3
    ),
    potentials = data.table(id_trans = 1L, cell = seq_len(N_CELLS), value = p),
    method = method,
    area_dist = "normal",
    avoid_aggregation = avoid_aggregation,
    batch_size = batch_size,
    n_bins = 100L
  )
}

# per scale: the percentile of each cell, and its distribution if change follows the potentials
references <- lapply(potentials, function(p) {
  list(cell = p, neighborhood = window_mean(p)) |>
    lapply(function(ranked_by) {
      percentile <- frank(ranked_by, ties.method = "average") / N_CELLS
      list(percentile = percentile, cdf = mass_cdf(percentile, p))
    })
})
distance_of <- function(cells, reference) {
  ks_distance(reference[["percentile"]][cells], reference[["cdf"]])
}

configs <- rowwiseDT(
  method= , area= , sd= , avoid= ,
  "uSAM"  ,     1 ,   0 , FALSE  ,
  "uPAM"  ,     1 ,   0 , FALSE  ,
  "uPAM"  ,     4 ,   1 , FALSE  ,
  "uPAM"  ,     4 ,   1 , TRUE   ,
  "uPAM"  ,     9 , 1.5 , FALSE  ,
  "uPAM"  ,     9 , 1.5 , TRUE
)
test_config <- function(p, reference, method, area, sd, avoid) {
  changed <-
    replicate(
      N_MEMBERS,
      which(allocate_clumpy(p, method, area, sd, avoid) == 2L),
      simplify = FALSE
    ) |>
    unlist()
  data.table(
    mean_changes = length(changed) / N_MEMBERS,
    expected_changes = sum(p),
    d_cell = distance_of(changed, reference[["cell"]]),
    d_neighbourhood = distance_of(changed, reference[["neighborhood"]])
  )
}
results <-
  Map(
    \(p, reference) {
      configs[, test_config(p, reference, method, area, sd, avoid), by = .(method, area, sd, avoid)]
    },
    potentials,
    references
  ) |>
  rbindlist(idcol = "field")

# distances of ensembles in which every cell changes independently with its potential
null_distances <- function(p, reference) {
  replicate(
    N_NULL,
    replicate(N_MEMBERS, which(stats::runif(N_CELLS) < p), simplify = FALSE) |>
      unlist() |>
      distance_of(reference)
  )
}
nulls <- Map(\(p, by_scale) lapply(by_scale, \(x) null_distances(p, x)), potentials, references)

results[,
  `:=`(
    p_cell = simulated_p_value(d_cell, nulls[[field]][["cell"]]),
    p_neighbourhood = simulated_p_value(d_neighbourhood, nulls[[field]][["neighborhood"]]),
    null_q95_cell = quantile(nulls[[field]][["cell"]], 0.95),
    null_q95_neighbourhood = quantile(nulls[[field]][["neighborhood"]], 0.95)
  ),
  by = field
]
fwrite(results, file.path(OUT_DIR, "upam-bias.csv"))
results[, .(
  field,
  method,
  area,
  avoid,
  mean_changes,
  expected_changes,
  d_cell,
  p_cell,
  d_neighbourhood,
  p_neighbourhood
)] |>
  knitr::kable(digits = 3)

#' # The iteration alone: change frequency by decile of the potential
#'
#' Single cells on the white field. uSAM draws each cell once; uPAM draws repeatedly from the
#' remaining cells until the quota is met, in batches of about 1 % of the cells (auto), of one
#' pivot, or in one pass. The table gives the change frequency over the potential, 300
#' realisations each.

#| label: deciles
p <- potentials[["white"]]
decile <- cut(p, stats::quantile(p, seq(0, 1, 0.1)), include.lowest = TRUE, labels = FALSE)
mean_by_decile <- \(x) as.numeric(tapply(x, decile, mean))

variants <- list(
  uSAM = list(method = "uSAM", batch_size = 0L),
  `uPAM, batch auto` = list(method = "uPAM", batch_size = 0L),
  `uPAM, batch 1` = list(method = "uPAM", batch_size = 1L),
  `uPAM, one pass` = list(method = "uPAM", batch_size = -1L)
)
deciles <- data.table(decile = 1:10, mean_potential = mean_by_decile(p))
deciles[,
  names(variants) := lapply(variants, function(variant) {
    is_changed <- replicate(
      300L,
      allocate_clumpy(p, variant[["method"]], batch_size = variant[["batch_size"]]) == 2L
    )
    mean_by_decile(rowSums(is_changed) / 300) / mean_potential
  })
]
fwrite(deciles, file.path(OUT_DIR, "upam-bias-deciles.csv"))
knitr::kable(deciles, digits = 3)
