#' ---
#' title: "Fig. 2 case: does each allocator place change where its potentials say?"
#' date: last-modified
#' number-sections: true
#' ---
#'
#' Tests the placement of change of every map and ensemble of `010-fig2-ensembles.r` against an
#' unbiased draw (`?transition_percentiles`), once from the potentials the allocators were given
#' and once from the true probabilities. The null distributions are simulated: each cell draws its
#' transition independently. Also compares each ensemble's number of changes per transition and its
#' frequencies per cell with the potentials.
#'
#' Reads `results/fig2/`. Writes to `results/verification/`: `placement-ks-per-map.csv`,
#' `placement-ks.csv`, `placement-quantity.csv` and `placement-dispersion.csv`.

#| label: setup
#| output: false
library(data.table)
library(evolandexp)

RES_DIR <- "2026-09-paper-figures/results/fig2"
OUT_DIR <- "2026-09-paper-figures/results/verification"
dir.create(OUT_DIR, recursive = TRUE, showWarnings = FALSE)
read_result <- \(file) arrow::read_parquet(file.path(RES_DIR, file)) |> as.data.table()

cells <- read_result("cells.parquet")
changes <- read_result("changes.parquet")
runs <- fread(file.path(RES_DIR, "runs.csv"))

N_NULL_MAPS <- 2000L
N_NULL_ENSEMBLES <- 400L
n_members <- runs[allocator == "CLUMPY", .N]

#' # Reference distributions

#| label: references
prob <- read_result("potentials.parquet")[
  cells[, .(id_coord, anterior)],
  on = "id_coord",
  nomatch = NULL
][
  read_result("truth.parquet")[, .(id_coord, class, q)],
  on = .(id_coord, class),
  nomatch = NULL
]
prob[, .(pairs = .N, sum_p = sum(p), sum_q = sum(q)), keyby = .(anterior, class)]

# one row per cell and transition; every cell can make exactly two
pairs <-
  list(
    potentials = prob[, .(id_coord, anterior, class, p)],
    truth = prob[, .(id_coord, anterior, class, p = q)]
  ) |>
  lapply(\(x) transition_percentiles(x) |> setorder(id_coord, class))
stopifnot(
  "every cell must have two possible transitions" = pairs[["truth"]][, .N, by = id_coord][, all(
    N == 2L
  )]
)
unbiased <- lapply(pairs, \(x) x[, mass_cdf(percentile, p)])

#' # Null distribution of the distance

#| label: null-distribution
# the percentiles of the changes in one map, in which each cell draws the first, the second or
# no transition
draw_map <- function(pairs) {
  is_first <- c(TRUE, FALSE)
  p_first <- pairs[["p"]][is_first]
  p_second <- pairs[["p"]][!is_first]
  u <- stats::runif(length(p_first))
  makes_first <- u < p_first
  makes_second <- !makes_first & u < p_first + p_second
  c(
    pairs[["percentile"]][is_first][makes_first],
    pairs[["percentile"]][!is_first][makes_second]
  )
}
draw_distance <- function(reference, n_maps) {
  replicate(n_maps, draw_map(pairs[[reference]]), simplify = FALSE) |>
    unlist() |>
    ks_distance(unbiased[[reference]])
}

set.seed(20261118)
null_distances <- lapply(setNames(nm = names(pairs)), function(reference) {
  list(
    map = replicate(N_NULL_MAPS, draw_distance(reference, 1L)),
    ensemble = replicate(N_NULL_ENSEMBLES, draw_distance(reference, n_members))
  )
})
rapply(null_distances, \(d) c(median = median(d), q95 = quantile(d, 0.95)), how = "unlist")

#' # Every map and ensemble

#| label: maps
changed <-
  rbind(
    runs[, .(id_run, allocator)][changes, on = "id_run"],
    cells[
      anterior != observed,
      .(id_run = 0L, allocator = "observed", id_coord, simulated = observed)
    ]
  ) |>
  setnames("simulated", "class")
placed <-
  lapply(pairs, \(x) {
    x[changed, on = .(id_coord, class), .(allocator, id_run, percentile)]
  }) |>
  rbindlist(idcol = "reference")
stopifnot("a changed cell made a transition that has no potential" = !anyNA(placed))

per_map <- placed[,
  .(changes = .N, d = ks_distance(percentile, unbiased[[reference]])),
  by = .(reference, allocator, id_run)
][,
  p := simulated_p_value(d, null_distances[[reference]][["map"]]),
  by = reference
]
fwrite(per_map, file.path(OUT_DIR, "placement-ks-per-map.csv"))

# all changes of an allocator pooled; the observed and the rank-and-fill map are single maps
ensembles <- placed[,
  .(
    level = if (uniqueN(id_run) > 1L) "ensemble" else "map",
    ensemble_d = ks_distance(percentile, unbiased[[reference]])
  ),
  by = .(reference, allocator)
][,
  ensemble_p := simulated_p_value(ensemble_d, null_distances[[reference]][[level]]),
  by = .(reference, level)
]

placement <-
  per_map[,
    .(
      maps = .N,
      median_changes = as.numeric(median(changes)),
      median_d = median(d),
      share_rejected_5pct = mean(p < 0.05)
    ),
    by = .(reference, allocator)
  ][
    ensembles[, !"level"],
    on = .(reference, allocator)
  ] |>
  setorder(reference, median_d)
fwrite(placement, file.path(OUT_DIR, "placement-ks.csv"))
knitr::kable(placement, digits = 3)

#' # Quantity and frequency per cell
#'
#' If change is drawn independently from the potentials, as in uSAM, both z-scores are standard
#' normal. Allocators of patches or of a fixed quantity need not pass the second test.

#| label: quantity
members <- runs[allocator != "rank-and-fill", .(members = .N), by = allocator]
probabilities <- pairs[["potentials"]][, .(id_coord, anterior, class, p)]
counts <- changed[
  allocator %in% members[["allocator"]]
][
  probabilities,
  on = .(id_coord, class),
  nomatch = NULL
]

# over the realisations that make the transition at least once
quantity <- counts[,
  .(members = uniqueN(id_run), mean_changes = .N / uniqueN(id_run)),
  keyby = .(allocator, anterior, class)
][
  probabilities[, .(expected = sum(p), variance = sum(p * (1 - p))), by = .(anterior, class)],
  on = .(anterior, class),
  `:=`(expected = i.expected, z = (mean_changes - i.expected) / sqrt(i.variance / members))
][,
  .(allocator, transition = paste(anterior, "->", class), members, mean_changes, expected, z)
]
fwrite(quantity, file.path(OUT_DIR, "placement-quantity.csv"))
knitr::kable(quantity, digits = 2)

#| label: dispersion
# Pearson's X^2 over the two transitions and the stay of each cell. A change where the potential
# is 0 is impossible under the null hypothesis and counted apart.
frequencies <- members[,
  copy(probabilities),
  by = .(allocator, members)
][
  counts[, .(k = .N), by = .(allocator, id_coord, class)],
  on = .(allocator, id_coord, class),
  k := i.k
] |>
  setnafill(fill = 0L, cols = "k")
outcomes <- rbind(
  frequencies[, .(allocator, members, id_coord, n = k, expected = members * p)],
  frequencies[,
    .(n = members[1] - sum(k), expected = members[1] * (1 - sum(p))),
    by = .(allocator, members, id_coord)
  ]
)
dispersion <- outcomes[,
  .(
    cells = uniqueN(id_coord),
    changes_where_p_is_0 = sum(n[expected <= 0]),
    x2 = sum(((n - expected)^2 / expected)[expected > 0]),
    df = sum(expected > 0) - uniqueN(id_coord[expected > 0])
  ),
  by = .(allocator, members)
][,
  z := (x2 - df) / sqrt(2 * df)
]
fwrite(dispersion, file.path(OUT_DIR, "placement-dispersion.csv"))
knitr::kable(dispersion, digits = 2)
