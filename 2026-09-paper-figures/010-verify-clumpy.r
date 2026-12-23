#' ---
#' title: "Verification: evoland's CLUMPY allocators against the reference clumpy"
#' date: last-modified
#' number-sections: true
#' ---
#'
#' Compares evoland's C++ CLUMPY with the Python implementation it was translated from
#' ([mmyrte/clumpy](https://github.com/mmyrte/clumpy)) in three checks:
#'
#' 1. uSAM, end to end: clumpy's uniform random numbers are replayed into evoland's allocator, and
#'    both must give the same map.
#' 2. uPAM's patch grower on random scenarios with a prescribed patch area and elongation.
#' 3. The number of cells drawn per patch.
#'
#' The Python side is `010-verify-clumpy/clumpy_reference.py`. Needs an evoland.plus source
#' checkout (`?load_evoland_source`), the repository's uv environment (`?project_python`) and a C
#' compiler. Writes `clumpy-*.csv` and `versions.csv` to `results/verification/`, and stops if the
#' first or second check fails.

#| label: setup
#| output: false
library(data.table)
library(evolandexp)
evoland_commit <- load_evoland_source()

STEP_DIR <- "2026-09-paper-figures/010-verify-clumpy"
RES_DIR <- "2026-09-paper-figures/results/verification"
dir.create(RES_DIR, recursive = TRUE, showWarnings = FALSE)
work_dir <- tempfile("verify-clumpy-")
dir.create(work_dir)

run_reference <- function(...) {
  status <- system2(project_python(), c(file.path(STEP_DIR, "clumpy_reference.py"), ...))
  stopifnot("the reference clumpy failed" = status == 0L)
}
write_result <- \(x, file) fwrite(x, file.path(RES_DIR, file))

#' # uSAM: the whole allocator on clumpy's random numbers
#'
#' Random landscapes of four classes with a block without data, and four transitions, so that the
#' pivot test has to choose between two transitions and the stay. evoland runs through
#' `alloc_clumpy_spec()$one_period()`, which `allocate()` calls, on a context built in memory. It
#' must also consume exactly the random numbers clumpy drew.

#| label: usam-functions
N_SIDE <- 60L
N_CASES <- 20L
TRANSITIONS <- data.table(
  id_trans = 1:4,
  id_lulc_anterior = c(1L, 1L, 3L, 3L),
  id_lulc_posterior = c(2L, 3L, 1L, 2L)
)

make_usam_case <- function() {
  grid <- CJ(row = seq_len(N_SIDE), col = seq_len(N_SIDE))[, cell := .I]
  grid[, lulc := sample(1:4, .N, replace = TRUE, prob = c(0.45, 0.15, 0.3, 0.1))]
  # away from the edges, so that the extent of the grid is the full square
  grid[row %in% 20:29 & col %in% 30:41, lulc := NA_integer_]
  # each cell splits its probability of change between the two transitions of its class
  potentials <- lapply(c(1L, 3L), function(class) {
    cell <- grid[lulc == class, cell]
    p_change <- stats::rbeta(length(cell), 0.6, 4)
    p_first <- stats::runif(length(cell))
    data.table(
      id_trans = rep(TRANSITIONS[id_lulc_anterior == class, id_trans], each = length(cell)),
      cell = rep(cell, times = 2L),
      value = c(p_change * p_first, p_change * (1 - p_first))
    )
  }) |>
    rbindlist()
  # a quarter of them are left out
  list(grid = grid, potentials = potentials[stats::runif(.N) > 0.25])
}

allocate_clumpy <- function(x, case, case_dir) {
  dir.create(case_dir)
  write_input <- \(x, file) fwrite(x, file.path(case_dir, file))
  write_input(x[["grid"]][, .(cell, lulc = fcoalesce(lulc, -1L))], "landscape.csv")
  write_input(
    TRANSITIONS[, .(id_trans, from = id_lulc_anterior, to = id_lulc_posterior)],
    "transitions.csv"
  )
  write_input(
    x[["potentials"]][, .(id_trans, cell, value = sprintf("%.17g", value))],
    "potentials.csv"
  )
  writeLines(as.character(1000L * case), file.path(case_dir, "seed.txt"))
  run_reference("usam", case_dir, case_dir)
  list(
    posterior = fread(file.path(case_dir, "posterior.csv"))[lulc != -1L],
    uniforms = scan(file.path(case_dir, "uniforms.csv"), quiet = TRUE),
    n_fallthrough = as.integer(readLines(file.path(case_dir, "fallthrough.txt")))
  )
}

# what evoland's allocation_context() would read from a database; id_coord is the cell number
make_context <- function(x) {
  coords <- x[["grid"]][
    !is.na(lulc),
    .(id_coord = cell, lon = (col - 0.5) * 100, lat = (N_SIDE - row + 0.5) * 100)
  ]
  setattr(coords, "epsg", 2056L)
  setattr(coords, "resolution", 100)
  ctx <- list(
    anterior = x[["grid"]][!is.na(lulc), .(id_coord = cell, id_lulc = lulc)],
    viable_trans = TRANSITIONS,
    quota = TRANSITIONS[, .(id_trans, rate = 0, n_anterior = 0L, quota = 0L)],
    potentials = x[["potentials"]][, .(id_trans, id_coord = cell, value)],
    # patches of one cell select uSAM, as in allocate()
    alloc_params = TRANSITIONS[, .(
      id_trans,
      mean_patch_size = 1,
      patch_size_variance = 0,
      patch_elongation = NA_real_
    )],
    grid = coords_grid(coords)
  )
  stopifnot("grid cells must be the raster's cells" = ctx$grid$cells[, all(cell == id_coord)])
  ctx
}

allocate_evoland <- function(ctx, uniforms) {
  previous_kind <- RNGkind()[1]
  on.exit(RNGkind(previous_kind))
  RNGkind("user-supplied")
  .C("replay_set", as.double(uniforms), length(uniforms))
  posterior <- suppressMessages(alloc_clumpy_spec()$one_period(ctx))
  c(list(posterior = posterior), .C("replay_state", pos = 0L, over = 0L))
}

compare_usam <- function(case) {
  set.seed(case)
  x <- make_usam_case()
  clumpy <- allocate_clumpy(x, case, file.path(work_dir, sprintf("usam-%02d", case)))
  evoland <- allocate_evoland(make_context(x), clumpy[["uniforms"]])
  maps <- x[["grid"]][
    clumpy[["posterior"]],
    on = "cell",
    .(id_coord = cell, anterior = lulc, clumpy = i.lulc)
  ][
    evoland[["posterior"]],
    on = "id_coord",
    nomatch = NULL
  ]
  data.table(
    case,
    cells = nrow(maps),
    changed_clumpy = maps[, sum(clumpy != anterior)],
    changed_evoland = maps[, sum(id_lulc != anterior)],
    cells_differing = maps[, sum(id_lulc != clumpy)],
    uniforms_drawn_clumpy = length(clumpy[["uniforms"]]),
    uniforms_used_evoland = evoland[["pos"]],
    uniforms_past_end = evoland[["over"]],
    gart_fallthrough = clumpy[["n_fallthrough"]]
  )
}

#| label: usam
# the generator that replays the random numbers
file.copy(file.path(STEP_DIR, "replay_rng.c"), work_dir)
replay_lib <- file.path(work_dir, "replay_rng.so")
status <- system2(
  file.path(R.home("bin"), "R"),
  c("CMD", "SHLIB", "-o", replay_lib, file.path(work_dir, "replay_rng.c")),
  stdout = FALSE
)
stopifnot("could not compile replay_rng.c" = status == 0L)
dyn.load(replay_lib)

usam <- lapply(seq_len(N_CASES), compare_usam) |> rbindlist()
write_result(usam, "clumpy-usam.csv")
knitr::kable(usam)
usam[, .(
  cases = .N,
  cells = sum(cells),
  changed = sum(changed_clumpy),
  cells_differing = sum(cells_differing),
  uniforms_unmatched = sum(uniforms_drawn_clumpy != uniforms_used_evoland) + sum(uniforms_past_end)
)]
stopifnot(
  "uSAM: evoland and clumpy maps differ" = usam[, all(cells_differing == 0L)],
  "uSAM: evoland did not consume exactly clumpy's random numbers" = {
    usam[, all(uniforms_drawn_clumpy == uniforms_used_evoland & uniforms_past_end == 0L)]
  }
)

#' # uPAM: the patch grower
#'
#' evoland's `grow_patch_cpp()` against clumpy as shipped, and against variants of clumpy without
#' the documented differences: the filling of hollows, and approximate elongation moments. Every
#' scenario is a small map with other patches already allocated in this step, random or equal
#' potentials, and a random pivot, area and target elongation.

#| label: patches
N_PATCHES <- 2000L
PATCH_SIDE <- 16L

make_scenario <- function(id) {
  n <- PATCH_SIDE^2
  anterior <- sample(1:3, n, replace = TRUE, prob = c(0.8, 0.12, 0.08))
  # cells already changed from 1 to 2: other patches, which aggregation avoidance must not touch
  lulc <- replace(anterior, anterior == 1L & stats::runif(n) < 0.03, 2L)
  has_equal_potentials <- id %% 5L == 0L
  potential <- if (has_equal_potentials) 1 else stats::runif(n, 0.01, 1)
  pivots <- which(anterior == 1L & lulc == 1L)
  list(
    id = id,
    nrow = PATCH_SIDE,
    ncol = PATCH_SIDE,
    land = lulc,
    ant = anterior,
    proba = ifelse(anterior == 1L, potential, 0),
    pivot = pivots[sample.int(length(pivots), 1L)],
    area = sample.int(16L, 1L),
    # not elongations that a small patch can have exactly, where clumpy would divide by 0
    elongation = sample(c(0.31, 0.57, 0.83), 1L),
    from = 1L,
    to = 2L,
    avoid_aggregation = id %% 2L == 0L,
    equal_potentials = has_equal_potentials
  )
}

neighbors <- raster_neighbors_cpp(PATCH_SIDE, PATCH_SIDE)
grow_patch_evoland <- function(scenario) {
  grow_patch_cpp(
    landscape = scenario[["land"]],
    ant_landscape = scenario[["ant"]],
    probs = scenario[["proba"]],
    nbr_above = neighbors[["above"]],
    nbr_below = neighbors[["below"]],
    nbr_left = neighbors[["left"]],
    nbr_right = neighbors[["right"]],
    pivot = scenario[["pivot"]],
    target_area = scenario[["area"]],
    from_class = scenario[["from"]],
    to_class = scenario[["to"]],
    elongation = scenario[["elongation"]],
    ncol = scenario[["ncol"]],
    avoid_aggregation = scenario[["avoid_aggregation"]]
  )
}

set.seed(4242)
scenarios <- lapply(seq_len(N_PATCHES), make_scenario)
patch_dir <- file.path(work_dir, "patches")
dir.create(patch_dir)
jsonlite::write_json(
  scenarios,
  file.path(patch_dir, "scenarios.json"),
  auto_unbox = TRUE,
  digits = NA
)
run_reference("patch", patch_dir, patch_dir)

patches_evoland <- lapply(scenarios, function(scenario) {
  cells <- grow_patch_evoland(scenario)
  data.table(
    scenario = scenario[["id"]],
    evoland_size = length(cells),
    evoland_cells = paste(sort(cells), collapse = " ")
  )
}) |>
  rbindlist()
scenario_settings <-
  scenarios |>
  lapply(`[`, c("id", "area", "elongation", "avoid_aggregation", "equal_potentials")) |>
  rbindlist() |>
  setnames("id", "scenario")

patches <-
  fread(file.path(patch_dir, "patches.csv"), colClasses = list(character = "cells"))[
    patches_evoland,
    on = "scenario"
  ][
    scenario_settings,
    on = "scenario"
  ][,
    same := size == evoland_size & cells == evoland_cells
  ]
patch_summary <- patches[,
  .(
    scenarios = .N,
    identical = sum(same),
    share_identical = mean(same),
    success_clumpy = sum(size > 0),
    success_evoland = sum(evoland_size > 0),
    only_success_differs = sum(!same & (size > 0) != (evoland_size > 0))
  ),
  keyby = .(variant, avoid_aggregation)
]
write_result(patch_summary, "clumpy-patch-summary.csv")
knitr::kable(patch_summary, digits = 3)

#' Candidates that tie in exact arithmetic are decided by round-off, differently in the two
#' implementations. `clumpy_reference.py ties` enumerates every patch the grower can produce if
#' each exact tie may go either way, and evoland's patch must be one of them.

#| label: ties
patches_evoland[, .(scenario, cells = evoland_cells)] |>
  fwrite(file.path(patch_dir, "evoland.csv"))
run_reference("ties", patch_dir, patch_dir)
patches <- patches[fread(file.path(patch_dir, "ties.csv")), on = "scenario"]
write_result(patches, "clumpy-patches.csv")

ties_summary <- patches[
  variant == "clumpy, no hollow-fill, exact moments"
][,
  # without avoidance, clumpy fails a patch that runs out of neighbors, while evoland keeps it
  no_neighbor_left := !same & size == 0L & evoland_size > 0L & !avoid_aggregation
][,
  .(
    scenarios = .N,
    identical_to_clumpy_variant = sum(same),
    differ_no_neighbour_left = sum(no_neighbor_left),
    differ_by_exact_ties = sum(!same & evoland_reachable & !no_neighbor_left),
    not_reachable = sum(!evoland_reachable),
    with_exact_ties = sum(n_outcomes > 1L),
    max_outcomes = max(n_outcomes)
  ),
  keyby = .(avoid_aggregation, equal_potentials)
]
write_result(ties_summary, "clumpy-patch-ties.csv")
knitr::kable(ties_summary)
stopifnot(
  "uPAM grower: the tie enumeration was cut off" = patches[, !anyNA(evoland_reachable)],
  "uPAM grower: evoland grew a patch that the grower cannot produce" = {
    patches[, all(evoland_reachable)]
  }
)

#' # Patch areas
#'
#' Both draw from a normal distribution clamped at 1. A clumpy patch gets the next larger integer
#' number of cells, an evoland patch the nearest, so their means differ by about half a cell.

#| label: areas
N_DRAWS <- 100000L
compare_areas <- function(id, mean, sd) {
  area_dir <- file.path(work_dir, sprintf("areas-%d", id))
  dir.create(area_dir)
  run_reference("areas", area_dir, mean, sd, N_DRAWS, 1L)
  clumpy <- fread(file.path(area_dir, "areas.csv"))[["cells"]]
  set.seed(id)
  evoland <- replicate(N_DRAWS, sample_normal_area_cpp(mean, sd^2))
  data.table(
    area_mean = mean,
    area_sd = sd,
    mean_cells_clumpy = base::mean(clumpy),
    mean_cells_evoland = base::mean(evoland),
    sd_cells_clumpy = stats::sd(clumpy),
    sd_cells_evoland = stats::sd(evoland)
  )
}
areas <- rbind(
  compare_areas(1L, mean = 3, sd = 1),
  compare_areas(2L, mean = 3, sd = 3),
  compare_areas(3L, mean = 10, sd = 1),
  compare_areas(4L, mean = 10, sd = 3)
)
write_result(areas, "clumpy-areas.csv")
knitr::kable(areas, digits = 3)

#' # Versions

#| label: versions
versions <- data.table(
  component = c("evoland.plus", "clumpy (Python)", "R", "Python"),
  version = c(
    evoland_commit,
    system2(
      project_python(),
      c("-c", shQuote("import importlib.metadata as m; print(m.version('clumpy'))")),
      stdout = TRUE
    ),
    R.version.string,
    system2(project_python(), "--version", stdout = TRUE)
  )
)
write_result(versions, "versions.csv")
knitr::kable(versions)
