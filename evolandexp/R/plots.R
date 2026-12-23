#' Style of the Metric Figures
#'
#' `metric_labels()` names the single-map metrics the figures compare. `theme_metrics()` is the
#' theme they share, `COL_INK` and `COL_MUTED` its text colors, and `OKABE_ITO` the qualitative
#' palette. `plot_metric_correlations()` draws the rank correlations between columns as tiles.
#'
#' @param data data.table with one row per map.
#' @param columns Named character vector: the columns to correlate, named by their labels.
#' @param text_size Size of the coefficients.
#' @return `metric_labels()`: a data.table of `metric` (the column in the result files), `label`
#'   and `short` label. The others: a ggplot2 theme and a ggplot.
#' @export
metric_labels <- function() {
  data.table::rowwiseDT(
    metric=                     , label=                                      , short=           ,
    "figure_of_merit"           , "Figure of merit"                           , "FoM"            ,
    "ksim"                      , "Kappa Simulation"                          , "KSim"           ,
    "fks_r4"                    , "Fuzzy Kappa Simulation (r = 4)"            , "FKS"            ,
    "similarity_of_differences" , "Similarity of differences"                 , "SoD"            ,
    "auc_transition"            , "TOC AUC, per transition"                   , "AUC"            ,
    "allocation_disagreement"   , "Allocation disagreement (lower is better)" , "alloc. disagr." ,
    "brier"                     , "Brier score (lower is better)"             , "Brier"
  )
}

#' @rdname metric_labels
#' @export
OKABE_ITO <- c(
  orange = "#E69F00",
  sky_blue = "#56B4E9",
  green = "#009E73",
  blue = "#0072B2",
  vermilion = "#D55E00",
  purple = "#CC79A7"
)

#' @rdname metric_labels
#' @export
COL_INK <- "#1a1a1a"

#' @rdname metric_labels
#' @export
COL_MUTED <- "#555555"

#' @rdname metric_labels
#' @export
theme_metrics <- function() {
  ggplot2::theme_minimal(base_size = 9) +
    ggplot2::theme(
      plot.title = ggplot2::element_text(size = 9, face = "bold", hjust = 0),
      plot.subtitle = ggplot2::element_text(size = 7.5, colour = COL_MUTED),
      strip.text = ggplot2::element_text(size = 7.5, hjust = 0),
      panel.grid.minor = ggplot2::element_blank(),
      panel.grid.major = ggplot2::element_line(colour = "#e6e6e6", linewidth = 0.3),
      legend.position = "bottom",
      legend.title = ggplot2::element_blank(),
      legend.text = ggplot2::element_text(size = 7)
    )
}

#' @rdname metric_labels
#' @export
plot_metric_correlations <- function(data, columns, text_size = 2.2) {
  rho <-
    as.matrix(data[, columns, with = FALSE]) |>
    stats::cor(method = "spearman", use = "pairwise.complete.obs")
  tiles <- data.table(
    a = factor(names(columns)[row(rho)], levels = names(columns)),
    b = factor(names(columns)[col(rho)], levels = rev(names(columns))),
    rho = as.vector(rho)
  )
  ggplot2::ggplot(tiles, ggplot2::aes(a, b, fill = rho)) +
    ggplot2::geom_tile(colour = "white", linewidth = 0.6) +
    ggplot2::geom_text(
      ggplot2::aes(label = sprintf("%.2f", rho)),
      size = text_size,
      colour = COL_INK
    ) +
    ggplot2::scale_fill_gradient2(
      low = "#b2182b",
      mid = "#f1f0ed",
      high = "#2166ac",
      limits = c(-1, 1),
      name = "Spearman"
    ) +
    ggplot2::coord_equal() +
    ggplot2::labs(x = NULL, y = NULL) +
    theme_metrics() +
    ggplot2::theme(
      panel.grid = ggplot2::element_blank(),
      axis.text.x = ggplot2::element_text(angle = 45, hjust = 1),
      legend.position = "right"
    )
}
