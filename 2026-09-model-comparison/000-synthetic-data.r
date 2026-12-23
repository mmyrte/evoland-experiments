#' ---
#' title: "Synthetic benchmark data"
#' date: last-modified
#' number-sections: true
#' ---
#'
#' With `PIE_DATASET=synthetic`, the benchmark runs on a synthetic landscape with a known change
#' process (`?synthetic_process`) instead of the PIE maps. This step writes it in the format of
#' `000-pie-data.r`, on PIE's three classes; the years only label the periods. The factors are
#' `ef_001.tif` accessibility, `ef_002.tif` site quality, `ef_003.tif` distance to built land in
#' 1985.

#| label: setup
#| output: false
library(terra)
library(evolandexp)
source("2026-09-model-comparison/common.r")
only_for_dataset("synthetic")

N_ROW <- 300L
N_COL <- 340L
set.seed(2026L)

#| label: landscape
template <- terra::rast(
  nrows = N_ROW,
  ncols = N_COL,
  xmin = 200000,
  xmax = 200000 + 100 * N_COL,
  ymin = 900000,
  ymax = 900000 + 100 * N_ROW,
  crs = "EPSG:26986"
)
drivers <- make_drivers(template)

# The process has the classes forest 1, arable 2, urban 3 and lake 4. Arable is PIE's "other", and
# so is the lake, which CLUMondo cannot hold.
to_pie <- function(map) terra::classify(map, rbind(c(1, 1), c(2, 3), c(3, 2), c(4, 3)))
from_pie <- function(map) terra::classify(map, rbind(c(1, 1), c(2, 3), c(3, 2)))
step_pie <- function(map) from_pie(map) |> step_process(drivers) |> to_pie()

lu_1985 <- make_landscape(template, drivers) |> to_pie()
lu_1991 <- step_pie(lu_1985)
lu_1999 <- step_pie(lu_1991)
dist_built <- terra::distance(terra::ifel(lu_1985 == LULC_CLASSES[["built"]], 1, NA))

#| label: study-area
# The process ran on the full grid; a ragged north-east corner is cut off, because CLUinPy drops
# the last class from its demand on a map without cells outside the study area
relative_position <- (terra::init(template, "x") - terra::xmin(template)) /
  (100 * N_COL) +
  (terra::init(template, "y") - terra::ymin(template)) / (100 * N_ROW)
is_outside <- relative_position + 0.25 * smooth_field(template, w = 9) > 1.85

lu <- c(lu_1985, lu_1991, lu_1999) |>
  setNames(paste0("lu_", names(ID_PERIODS))) |>
  terra::mask(is_outside, maskvalues = TRUE)
ef <- c(drivers[["accessibility"]], drivers[["site_quality"]], dist_built) |>
  setNames(paste0("ef_00", 1:3)) |>
  terra::mask(is_outside, maskvalues = TRUE)

#| label: write
write_benchmark_data(lu, ef)

#' # Observed change
#'
#' Calibration period, 1985 → 1991:

#| label: crosstab
crosstab_years(lu, 1985, 1991)
#' Validation period, 1991 → 1999:
crosstab_years(lu, 1991, 1999)
#' Share of cells that change, per period:
c(
  calibration = mean(values(lu[[1]] != lu[[2]]), na.rm = TRUE),
  validation = mean(values(lu[[2]] != lu[[3]]), na.rm = TRUE),
  cells_in_study_area = sum(!is.na(values(lu[[1]])))
)

#| label: plot
#| fig-asp: 0.35
plot(lu, nc = 3, col = LULC_COLORS)
plot(ef, nc = 3)
