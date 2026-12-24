#' ---
#' title: "PIE benchmark: scaling"
#' date: last-modified
#' number-sections: true
#' ---
#'
#' Collects the scaling runs of `080-scaling/run.sh`: PIE tiled k × k, 0.11 to 4.1 million cells, one
#' realisation per tool, on a machine with 4 cores and 16 GiB. Reads from `outputs-k<k>/` the wall
#' time and peak resident memory of each step (`scaling/*.done`) and the wall times the steps
#' record per stage (`timings-*.csv`). Writes `figures/scaling-steps.csv`, `scaling-stages.csv` and
#' `scaling.pdf`.

#| label: setup
#| output: false
library(data.table)

PIE_DIR <- "2026-09-model-comparison"
FIGURES_DIR <- file.path(PIE_DIR, "figures")
SCALES <- c(1L, 2L, 3L, 4L, 6L)
N_CELLS_PIE <- 113563
MEMORY_LIMIT_GIB <- 12 # R_MAX_VSIZE in run.sh
outputs_dir <- \(k) file.path(PIE_DIR, paste0("outputs-k", k))

#' # Steps

#| label: steps
# "s", "m:s" or "h:m:s"; NA for a step that did not run
wall_seconds <- function(wall) {
  strsplit(wall, ":") |>
    vapply(\(part) sum(as.numeric(part) * 60^(rev(seq_along(part)) - 1)), numeric(1))
}
steps <-
  file.path(outputs_dir(SCALES), "scaling") |>
  list.files(pattern = "\\.done$", full.names = TRUE) |>
  vapply(readLines, character(1), n = 1L) |>
  fread(
    text = _,
    sep = ",",
    header = FALSE,
    na.strings = "",
    colClasses = "character",
    col.names = c("k", "step", "status", "wall", "peak_rss_kb")
  )
steps[,
  `:=`(k = as.integer(k), peak_rss_kb = as.numeric(peak_rss_kb))
][,
  `:=`(
    cells = N_CELLS_PIE * k^2,
    seconds = wall_seconds(wall),
    peak_rss_gib = peak_rss_kb / 2^20,
    outcome = fcase(
      status == "0"       , "ok"                           ,
      status == "124"     , "timeout"                      ,
      status == "skipped" , "skipped (calibration failed)" ,
      default = "failed"
    )
  )
]
fwrite(steps, file.path(FIGURES_DIR, "scaling-steps.csv"))
steps[order(step, k), .(step, k, cells, outcome, seconds, peak_rss_gib = round(peak_rss_gib, 2))]

#' # Stages within the steps

#| label: stages
stages <-
  setNames(outputs_dir(SCALES), SCALES) |>
  lapply(list.files, pattern = "^timings-.*\\.csv$", full.names = TRUE) |>
  lapply(\(paths) lapply(paths, fread) |> rbindlist()) |>
  rbindlist(idcol = "k") |>
  _[, k := as.integer(k)] |>
  setcolorder("k", after = "timestamp")
fwrite(stages, file.path(FIGURES_DIR, "scaling-stages.csv"))
dcast(stages, tool + stage ~ k, value.var = "seconds", fun.aggregate = sum, fill = NA)

#| label: fig
#| fig-width: 9
#| fig-height: 4
# scaling runs from before the steps were renumbered have the old names
CURRENT_NAMES <- c(
  "020-alloc-evoland-clumpy.r" = "030-alloc-evoland-clumpy.r",
  "020-alloc-evoland-dinamica.r" = "030-alloc-evoland-dinamica.r",
  "030-dinamica-native.r" = "015-dinamica-woe.r",
  "030-lulcc.r" = "040-alloc-lulcc.r",
  "030-cluinpy.r" = "040-alloc-cluinpy.r"
)
STEP_STYLE <- rowwiseDT(
  step=                          , label=                                     , color=    ,
  "010-evoland-calibrate.r"      , "evoland: set-up, neighbours, fit, predict" , "#2a78d6" ,
  "030-alloc-evoland-clumpy.r"   , "evoland: CLUMPY allocation"                , "#1baf7a" ,
  "030-alloc-evoland-dinamica.r" , "evoland: Dinamica allocation"              , "#eb6834" ,
  "015-dinamica-woe.r"           , "Dinamica: WoE calibration + allocation"    , "#eda100" ,
  "040-alloc-lulcc.r"            , "lulcc: GLM, CLUE-S, Ordered"               , "#e87ba4" ,
  "040-alloc-cluinpy.r"          , "CLUinPy: suitability + CLUMondo"           , "#4a3aa7"
)
drawn <- steps[
  step %in% names(CURRENT_NAMES),
  step := CURRENT_NAMES[step]
][
  STEP_STYLE,
  on = "step",
  nomatch = NULL
][
  order(cells)
]

plot_measure <- function(measure, ylab) {
  finished <- drawn[outcome == "ok"]
  plot(
    NA,
    log = "xy",
    xlim = range(drawn[["cells"]]),
    ylim = range(finished[[measure]], na.rm = TRUE),
    xlab = "cells",
    ylab = ylab
  )
  finished[, lines(cells, get(measure), col = color[1], lwd = 2), by = step]
  finished[, points(cells, get(measure), col = color, pch = 16)]
}
plot_scaling <- function() {
  previous <- par(mfrow = c(1, 2), mar = c(4, 4.5, 1, 1), cex = 0.8, las = 1)
  on.exit(par(previous))
  plot_measure("seconds", "wall time (s)")
  plot_measure("peak_rss_gib", "peak resident memory (GiB)")
  abline(h = MEMORY_LIMIT_GIB, lty = 2, col = "grey50")
  # crosses: the memory of steps that ran out of it or of time
  drawn[
    outcome %in% c("failed", "timeout"),
    points(cells, pmin(peak_rss_gib, 16), col = color, pch = 4, cex = 1.5, lwd = 2)
  ]
  STEP_STYLE[,
    legend("topleft", legend = label, col = color, lwd = 2, bty = "n", cex = 0.75)
  ]
}
invisible(plot_scaling())
cairo_pdf(file.path(FIGURES_DIR, "scaling.pdf"), width = 9, height = 4)
invisible(plot_scaling())
invisible(dev.off())
