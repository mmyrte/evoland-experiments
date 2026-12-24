#' ---
#' title: "Verification: evoland's greedy allocator against lulcc's Ordered model"
#' date: last-modified
#' number-sections: true
#' ---
#'
#' Allocates the same demand on the same random landscapes and potentials with evoland's
#' `alloc_greedy_spec()` and lulcc's Ordered model, and compares the maps cell by cell. lulcc fills
#' class totals and evoland transition counts, so the maps must be identical only where the two
#' amount to the same:
#'
#' | case | transitions | expected |
#' | --- | --- | --- |
#' | one transition | 1 → 2 | identical |
#' | two disjoint transitions | 1 → 2, 3 → 4 | identical |
#' | ties | as above, potentials rounded to 0.01 | identical (both take tied cells in cell order) |
#' | two sources | 1 → 2, 3 → 2 | different: lulcc fills class 2 from either source |
#' | swap | 1 → 2, 2 → 1 | different: lulcc sees the net change only |
#'
#' lulcc is run through its internal `.ordered()` and, on the cases expected to be identical,
#' through its full interface, which takes the class probabilities from fitted models
#' (`?lulcc_fixed_models`).
#'
#' Needs an evoland.plus source checkout (`?load_evoland_source`) and lulcc 1.0.4. Writes
#' `results/verification/greedy-lulcc.csv` and `greedy-lulcc-summary.csv`, and stops if a map that
#' should be identical differs.

#| label: setup
#| output: false
library(data.table)
library(evolandexp)
evoland_commit <- load_evoland_source()

RES_DIR <- "2026-09-paper-figures/results/verification"
dir.create(RES_DIR, recursive = TRUE, showWarnings = FALSE)

N_SIDE <- 50L
N_LANDSCAPES <- 10L
CLASSES <- 1:4
CASES <- list(
  `one transition` = list(from = 1L, to = 2L, digits = NA, expected = "identical"),
  `two disjoint transitions` = list(
    from = c(1L, 3L),
    to = c(2L, 4L),
    digits = NA,
    expected = "identical"
  ),
  ties = list(from = c(1L, 3L), to = c(2L, 4L), digits = 2L, expected = "identical"),
  `two sources` = list(from = c(1L, 3L), to = c(2L, 2L), digits = NA, expected = "different"),
  swap = list(from = c(1L, 2L), to = c(2L, 1L), digits = NA, expected = "different")
)

#' # One case on one landscape

#| label: make-case
make_case <- function(case, seed) {
  set.seed(seed)
  lulc <- sample(CLASSES, N_SIDE^2, replace = TRUE, prob = c(0.4, 0.2, 0.3, 0.1))
  viable <- data.table(
    id_trans = seq_along(case[["from"]]),
    id_lulc_anterior = case[["from"]],
    id_lulc_posterior = case[["to"]]
  )
  # at least 1e-4, so that the bounded logit of the lulcc interface keeps them apart from 0
  draw_potentials <- function(n) {
    p <- stats::rbeta(n, 0.7, 6) * 0.5 / nrow(viable) + 1e-4
    digits <- case[["digits"]]
    if (is.na(digits)) p else pmax(round(p, digits), 10^-digits)
  }
  potentials <- viable[,
    {
      id_coord <- which(lulc == id_lulc_anterior)
      .(id_coord, value = draw_potentials(length(id_coord)))
    },
    by = id_trans
  ]
  # a share of each source class, well below its number of cells
  quota <- viable[,
    .(quota = as.integer(round(sum(lulc == id_lulc_anterior) * stats::runif(1, 0.03, 0.12)))),
    by = id_trans
  ]
  list(lulc = lulc, viable = viable, potentials = potentials, quota = quota)
}

# the class totals the transition counts imply, and lulcc's order: growing classes first
class_demand <- function(x) {
  before <- tabulate(x[["lulc"]], length(CLASSES))
  flows <- x[["quota"]][x[["viable"]], on = "id_trans"]
  net <- vapply(
    CLASSES,
    \(class) {
      flows[, sum(quota[id_lulc_posterior == class]) - sum(quota[id_lulc_anterior == class])]
    },
    integer(1)
  )
  list(before = before, after = before + net, order = c(CLASSES[net > 0], CLASSES[net <= 0]))
}

#| label: allocators
allocate_evoland <- function(x, arbitration, order = NULL) {
  ctx <- list(
    anterior = data.table(id_coord = seq_along(x[["lulc"]]), id_lulc = x[["lulc"]]),
    viable_trans = x[["viable"]],
    quota = x[["quota"]],
    potentials = x[["potentials"]]
  )
  alloc_greedy_spec(arbitration, order)$one_period(ctx) |>
    setorder(id_coord) |>
    _[["id_lulc"]]
}

class_probabilities <- function(x) {
  potentials_long(x[["potentials"]], x[["viable"]]) |>
    probability_matrix(
      data.table(id_coord = seq_along(x[["lulc"]]), anterior = x[["lulc"]]),
      CLASSES
    )
}

allocate_lulcc_core <- function(x, demand) {
  lulcc:::.ordered(
    tprob = `colnames<-`(class_probabilities(x), CLASSES),
    map0.vals = x[["lulc"]],
    demand = demand[["after"]],
    categories = CLASSES,
    order = demand[["order"]],
    stochastic = FALSE
  )
}

allocate_lulcc_interface <- function(x, demand) {
  grid <- raster::raster(
    nrows = N_SIDE,
    ncols = N_SIDE,
    xmn = 0,
    xmx = N_SIDE,
    ymn = 0,
    ymx = N_SIDE
  )
  # lulcc wants a second observed map, which it does not use to allocate
  lulc <- raster::setValues(grid, x[["lulc"]])
  obs <- lulcc::ObsLulcRasterStack(
    x = raster::stack(lulc, lulc) |> stats::setNames(c("lu_0", "lu_1")),
    pattern = "lu",
    categories = CLASSES,
    labels = paste0("c", CLASSES),
    t = c(0, 1)
  )
  suitability <-
    asplit(class_probabilities(x), 2L) |>
    lapply(\(p) raster::setValues(grid, as.vector(p))) |>
    raster::stack() |>
    lulcc_fixed_models(obs, cells = seq(1, N_SIDE^2, by = 7))
  model <-
    lulcc::OrderedModel(
      obs = obs,
      ef = suitability[["ef"]],
      models = suitability[["models"]],
      time = c(0, 1),
      demand = rbind(demand[["before"]], demand[["after"]]),
      order = demand[["order"]]
    ) |>
    lulcc::allocate(stochastic = FALSE)
  raster::values(model@output[[raster::nlayers(model@output)]])
}

#' # All cases

#| label: run
compare_maps <- function(lulcc, evoland, anterior) {
  is_changed <- lulcc != anterior | evoland != anterior
  data.table(
    cells = length(anterior),
    changed_lulcc = sum(lulcc != anterior),
    changed_evoland = sum(evoland != anterior),
    cells_differing = sum(lulcc != evoland),
    share_of_changed_differing = if (any(is_changed)) mean((lulcc != evoland)[is_changed]) else 0,
    class_totals_equal = all(tabulate(lulcc, 4L) == tabulate(evoland, 4L))
  )
}

compare_case <- function(case, seed) {
  x <- make_case(case, seed)
  demand <- class_demand(x)
  # evoland's fixed priority: transitions into the growing classes, in lulcc's order
  priority <- x[["viable"]][
    order(match(id_lulc_posterior, demand[["order"]]), id_trans),
    id_trans
  ]
  ordered <- allocate_evoland(x, "ordered", priority)
  core <- allocate_lulcc_core(x, demand)
  pairs <- list(
    `lulcc core vs evoland ordered` = list(core, ordered),
    `lulcc core vs evoland joint` = list(core, allocate_evoland(x, "joint"))
  )
  if (case[["expected"]] == "identical") {
    interface <- allocate_lulcc_interface(x, demand)
    pairs[["lulcc interface vs evoland ordered"]] <- list(interface, ordered)
    pairs[["lulcc interface vs lulcc core"]] <- list(interface, core)
  }
  lapply(pairs, \(maps) compare_maps(maps[[1]], maps[[2]], x[["lulc"]])) |>
    rbindlist(idcol = "comparison")
}

results <-
  lapply(CASES, \(case) {
    lapply(seq_len(N_LANDSCAPES), \(seed) compare_case(case, seed)) |>
      rbindlist(idcol = "landscape") |>
      _[, expected := case[["expected"]]]
  }) |>
  rbindlist(idcol = "case")
fwrite(results, file.path(RES_DIR, "greedy-lulcc.csv"))

#| label: summary
summary <- results[,
  .(
    landscapes = .N,
    identical = sum(cells_differing == 0L),
    cells_differing = sum(cells_differing),
    changed_cells = sum(changed_lulcc),
    share_of_changed_differing = round(mean(share_of_changed_differing), 3),
    class_totals_equal = all(class_totals_equal)
  ),
  keyby = .(case, expected, comparison)
][,
  evoland_commit := substr(evoland_commit, 1, 7)
]
fwrite(summary, file.path(RES_DIR, "greedy-lulcc-summary.csv"))
knitr::kable(summary)

stopifnot(
  "greedy: differs from lulcc where they are the same procedure" = {
    results[expected == "identical", all(cells_differing == 0L)]
  }
)
