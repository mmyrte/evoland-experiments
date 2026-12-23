#' ---
#' title: "Plum Island Ecosystems benchmark data"
#' date: last-modified
#' number-sections: true
#' ---
#'
#' Writes the Plum Island Ecosystems (PIE) case of [lulcc](https://github.com/simonmoulds/lulcc)
#' (Moulds et al. 2015) as GeoTIFFs, which every tool reads: a 434 × 497 grid of 100 m cells, of
#' which 113 563 are in the study area.
#'
#' | file in `data/` | content |
#' | --- | --- |
#' | `lu_{1985,1991,1999}.tif` | land use: 1 forest, 2 built, 3 other; NA outside the study area |
#' | `ef_001.tif`, `ef_002.tif`, `ef_003.tif` | elevation, slope, distance to built land in 1985 |
#'
#' The demand handed to every tool goes to `outputs/`: `demand_transitions_1991_1999.csv` and
#' `demand_class_totals.csv`.

#| label: setup
#| output: false
library(terra)
source("2026-09-model-comparison/common.r")
only_for_dataset("pie")
data("pie", package = "lulcc")

#| label: read
# lulcc's cells measure 99.92 x 99.95 m, but evoland's grid has square ones: moving the upper
# right corner (by 39 and 20 m) makes them 100 m without resampling
as_square_cells <- function(r) {
  x <- terra::rast(r)
  corner <- as.vector(terra::ext(x))[c("xmin", "ymin")]
  terra::ext(x) <- c(
    corner[["xmin"]],
    corner[["xmin"]] + 100 * terra::ncol(x),
    corner[["ymin"]],
    corner[["ymin"]] + 100 * terra::nrow(x)
  )
  # NAD83 / Massachusetts Mainland, which lulcc gives as a PROJ string
  terra::crs(x) <- "EPSG:26986"
  x
}

# k x k tiles, every other one mirrored so that the edges join up
tile_mirrored <- function(x, k) {
  if (k == 1L) {
    return(x)
  }
  tile_along <- function(x, direction, shift_by) {
    lapply(seq_len(k), \(i) {
      tile <- if (i %% 2 == 0) terra::flip(x, direction) else x
      shift_by(tile, i - 1)
    }) |>
      do.call(terra::merge, args = _)
  }
  x |>
    tile_along("horizontal", \(tile, i) {
      terra::shift(tile, dx = i * (terra::xmax(x) - terra::xmin(x)))
    }) |>
    tile_along("vertical", \(tile, i) {
      terra::shift(tile, dy = i * (terra::ymax(x) - terra::ymin(x)))
    })
}

read_layers <- function(from, to) {
  lapply(pie[from], as_square_cells) |>
    terra::rast() |>
    tile_mirrored(SCALE) |>
    setNames(to)
}
lu <- read_layers(paste0("lu_pie_", names(ID_PERIODS)), paste0("lu_", names(ID_PERIODS)))
ef <- read_layers(paste0("ef_00", 1:3), paste0("ef_00", 1:3)) |>
  # the study area: cells with land use in all years
  terra::mask(!is.na(sum(lu)), maskvalues = FALSE)

#| label: write
write_benchmark_data(lu, ef)
lu
ef

#' # Observed change
#'
#' Calibration period, 1985 → 1991:

#| label: crosstab
crosstab_years(lu, 1985, 1991)
#' Validation period, 1991 → 1999:
crosstab_years(lu, 1991, 1999)

#| label: plot
#| fig-asp: 0.35
plot(lu, nc = 3, col = LULC_COLORS)
plot(ef, nc = 3)
