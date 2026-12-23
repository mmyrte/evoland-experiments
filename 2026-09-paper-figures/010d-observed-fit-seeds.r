#' ---
#' title: "Diagnostic: does the observed change of Fig. 2 fit the true process too well?"
#' date: last-modified
#' number-sections: true
#' ---
#'
#' Repeats the test of `020-verify-placement.r` on the observed change (period 2 -> 3 of the
#' synthetic landscape of `010-fig2-ensembles.r`) for many landscape seeds: the
#' Kolmogorov-Smirnov distance between the changed cells' percentiles of their true probability
#' and an unbiased draw, with a p-value from simulated draws. If the process and the truth are
#' right, the p-values are uniform over the seeds.
#'
#' Reads `results/fig2/cells.parquet`, to check that seed 1337 reproduces Fig. 2. Writes
#' `results/verification/observed-fit-seeds.csv`.

#| label: setup
#| output: false
library(data.table)
library(evolandexp)

OUT_DIR <- "2026-09-paper-figures/results/verification"
dir.create(OUT_DIR, recursive = TRUE, showWarnings = FALSE)

N_GRID <- 90L
SEED_FIG2 <- 1337L
SEEDS <- c(1337L, seq_len(199L))
N_NULL <- 400L

#' # One seed

#| label: functions
# the percentiles of one independent categorical draw per cell with the true probabilities
draw_percentiles <- function(truth) {
  u <- stats::runif(uniqueN(truth[["cell"]]))
  truth[u[id_cell] >= lower & u[id_cell] < upper, percentile]
}

fit_one <- function(seed) {
  set.seed(seed)
  template <- synthetic_template(N_GRID)
  drivers <- make_drivers(template)
  lulc_2 <- make_landscape(template, drivers) |> step_process(drivers)
  lulc_3 <- step_process(lulc_2, drivers)
  anterior <- terra::values(lulc_2, mat = FALSE)
  posterior <- terra::values(lulc_3, mat = FALSE)

  # the interval of the uniform number of each cell in which it makes each of its transitions
  truth <-
    true_probs(lulc_2, drivers)[,
      .(cell, anterior = id_lulc_anterior, class, p = q)
    ] |>
    transition_percentiles() |>
    setorder(cell, class) |>
    _[,
      upper := cumsum(p),
      by = cell
    ][,
      `:=`(lower = c(0, upper[-.N]), id_cell = .GRP),
      by = cell
    ]
  unbiased <- truth[, mass_cdf(percentile, p)]

  changed <- data.table(cell = seq_along(anterior), class = posterior)[anterior != posterior]
  d <- truth[changed, on = .(cell, class), percentile] |> ks_distance(unbiased)
  d_null <- replicate(N_NULL, ks_distance(draw_percentiles(truth), unbiased))

  data.table(
    seed,
    changes = nrow(changed),
    expected_changes = truth[, sum(p)],
    d,
    null_median = stats::median(d_null),
    p = simulated_p_value(d, d_null),
    p_lower = (1 + sum(d_null <= d)) / (1 + N_NULL),
    lulc_3 = list(posterior)
  )
}

#' # All seeds

#| label: run
fits <- lapply(SEEDS, fit_one) |> rbindlist()

cells <-
  arrow::read_parquet("2026-09-paper-figures/results/fig2/cells.parquet") |>
  as.data.table() |>
  _[, cell := (row - 1L) * N_GRID + col]
is_fig2_reproduced <- all.equal(
  fits[seed == SEED_FIG2, lulc_3[[1]]][cells[["cell"]]],
  as.numeric(cells[["observed"]])
)
is_fig2_reproduced

fits[, lulc_3 := NULL]
fwrite(fits, file.path(OUT_DIR, "observed-fit-seeds.csv"))

#' `p` is small if the observed change is too far from the truth, `p_lower` if it is too close.
#' Each should be below 5 % for about 5 % of the seeds.

#| label: summary
others <- fits[seed != SEED_FIG2]
others[, .(
  seeds = .N,
  median_d = stats::median(d),
  median_null_d = stats::median(null_median),
  share_p_below_5pct = mean(p < 0.05),
  share_p_lower_below_5pct = mean(p_lower < 0.05),
  ks_uniform_p = suppressWarnings(stats::ks.test(p, "punif")[["p.value"]])
)] |>
  knitr::kable(digits = 3)
fits[seed == SEED_FIG2][, rank_of_d_among_seeds := mean(others[["d"]] <= d)] |>
  knitr::kable(digits = 4)
