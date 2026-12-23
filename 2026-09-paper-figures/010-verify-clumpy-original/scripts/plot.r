# Draws the curves of analyse.r: the cumulative share of change against the percentile of the
# probability among the candidate cells (left), and the gap of each median curve to the single-cell
# reference of the same implementation (right).
#
# CMP_ORIG  output directory of analyse.r: reads cdfs.rds, writes p_e-clumpy-orig-cmp.png

suppressMessages({
  library(data.table)
  library(ggplot2)
  library(patchwork)
})

orig_dir <- Sys.getenv("CMP_ORIG")
stopifnot("CMP_ORIG is not set" = nzchar(orig_dir))
cdfs <- readRDS(file.path(orig_dir, "cdfs.rds"))[["cdfs"]]

METHOD_COLORS <- c(
  "uSAM / mono-pixel" = "#1a1a1a",
  "uPAM, avoid ON" = "#c0392b",
  "uPAM, avoid OFF" = "#2471a3"
)
IMPL_LINETYPES <- c(
  "clumpy original (d398ffd)" = "solid",
  "clumpy repaired (HEAD + REPAIR)" = "11",
  "evoland 08bc07f" = "42",
  "evoland 1067810" = "4212"
)
IMPL_LINEWIDTHS <- c(0.9, 0.6, 0.5, 0.5) |> setNames(names(IMPL_LINETYPES))

# the variants drawn, on the ranger potentials and on clumpy's own; `reference` is the
# implementation whose uSAM the gap is taken to
VARIANTS <- rowwiseDT(
  ranger=                               , own=                         , method= , impl= , reference= ,
  "original mono-rangerpot"             , "original mono"              ,      1L ,    1L ,         1L ,
  "original upam-avoid-t0.01-rangerpot" , "original upam-avoid-t0.01"  ,      2L ,    1L ,         1L ,
  "original upam-merge-t0.01-rangerpot" , "original upam-merge-t0.01"  ,      3L ,    1L ,         1L ,
  "repaired mono-rangerpot"             , "repaired mono"              ,      1L ,    2L ,         2L ,
  "repaired upam-avoid-t0.01-rangerpot" , "repaired upam-avoid-t0.01"  ,      2L ,    2L ,         2L ,
  "repaired upam-merge-t0.01-rangerpot" , "repaired upam-merge-t0.01"  ,      3L ,    2L ,         2L ,
  "evo08-usam-ranger"                   , "evo08-usam-clumpy"          ,      1L ,    3L ,         3L ,
  "evo08-upam-ranger"                   , "evo08-upam-clumpy"          ,      2L ,    3L ,         3L ,
  "evo1067-merge-ranger"                , "evo1067-merge-clumpy"       ,      3L ,    4L ,         3L
)

# median curves of the variants on one set of potentials, and their gap to the reference
median_curves <- function(potentials) {
  curves <- cdfs[
    VARIANTS,
    on = c(variant = potentials),
    nomatch = NULL
  ][,
    .(true = median(cdf_true), pot = median(cdf_pot)),
    by = .(variant, x, method, impl, reference)
  ]
  curves[
    curves[method == 1L],
    on = .(reference, x),
    `:=`(gap_true = true - i.true, gap_pot = pot - i.pot)
  ][,
    `:=`(
      method = factor(names(METHOD_COLORS)[method], levels = names(METHOD_COLORS)),
      impl = factor(names(IMPL_LINETYPES)[impl], levels = names(IMPL_LINETYPES))
    )
  ][]
}

plot_curves <- function(curves, column, title, xlab, ylab, background) {
  ggplot(
    curves,
    aes(
      x,
      .data[[column]],
      colour = method,
      linetype = impl,
      linewidth = impl,
      group = variant
    )
  ) +
    background +
    geom_line() +
    scale_colour_manual(values = METHOD_COLORS, name = NULL, drop = FALSE) +
    scale_linetype_manual(values = IMPL_LINETYPES, name = NULL, drop = FALSE) +
    scale_linewidth_manual(values = IMPL_LINEWIDTHS, name = NULL, drop = FALSE) +
    scale_x_continuous(labels = \(share) paste0(share * 100, " %"), expand = c(0, 0)) +
    labs(title = title, x = xlab, y = ylab) +
    theme_minimal(base_size = 11) +
    theme(panel.grid.minor = element_blank(), plot.title = element_text(size = 10))
}
plot_shares <- function(curves, column, title, xlab) {
  diagonal <- geom_abline(slope = 1, intercept = 0, colour = "#bbbbbb", linetype = "22")
  plot_curves(curves, column, title, xlab, "cumulative share of change", diagonal) +
    coord_cartesian(xlim = c(0.5, 1), ylim = c(0, 1))
}
plot_gaps <- function(curves, column, title, xlab) {
  zero <- geom_hline(yintercept = 0, colour = "#888888")
  plot_curves(curves, column, title, xlab, "median CDF minus own uSAM", zero)
}

on_ranger <- median_curves("ranger")
on_own <- median_curves("own")
BY_TRUTH <- "percentile of the TRUE probability"
BY_POTENTIAL <- "percentile of the potential used"
panels <- list(
  plot_shares(on_ranger, "true", "(a) ranger potentials: by true probability", BY_TRUTH),
  plot_gaps(
    on_ranger,
    "gap_true",
    "(b) ranger potentials: gap to own uSAM / mono-pixel, true probability",
    BY_TRUTH
  ),
  plot_shares(on_ranger, "pot", "(c) ranger potentials: by the potentials used", BY_POTENTIAL),
  plot_gaps(
    on_ranger,
    "gap_pot",
    "(d) ranger potentials: gap to own uSAM / mono-pixel, potentials used",
    BY_POTENTIAL
  ),
  plot_shares(
    on_own,
    "pot",
    "(e) clumpy's own Bayes-eKDE potentials: by the potentials used",
    BY_POTENTIAL
  ),
  plot_gaps(
    on_own,
    "gap_pot",
    "(f) clumpy's own Bayes-eKDE potentials: gap to own uSAM / mono-pixel",
    BY_POTENTIAL
  )
)
figure <-
  wrap_plots(panels, ncol = 2, guides = "collect") +
  plot_annotation(
    title = "Fig. 2 landscape: original clumpy (2022, d398ffd, unedited) vs repaired clumpy vs evoland.plus",
    subtitle = paste0(
      "medians over 100 realisations; clumpy runs with threshold_update_P_Y = 0.01. Right: curve above 0 = less change in the\n",
      "top percentiles than the mono-pixel/uSAM run of the same implementation on the same potentials"
    )
  ) &
  theme(legend.position = "bottom", legend.box = "vertical") &
  guides(
    colour = guide_legend(order = 1, override.aes = list(linewidth = 0.8)),
    linetype = guide_legend(order = 2, keywidth = unit(1.4, "cm")),
    linewidth = guide_legend(order = 2)
  )
ggsave(
  file.path(orig_dir, "p_e-clumpy-orig-cmp.png"),
  figure,
  width = 12,
  height = 15,
  dpi = 200,
  bg = "white"
)
