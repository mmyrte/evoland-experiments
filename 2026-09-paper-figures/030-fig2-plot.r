#' ---
#' title: "Figure 2: ensembles vs. single maps (plot)"
#' date: last-modified
#' ---
#'
#' Draws from the results of `010-fig2-ensembles.r` and `020-validation-metrics.r` in
#' `results/fig2/`:
#'
#' - `figures/fig2a-fom.pdf`: the observed map, one realisation scored cell by cell, and how those
#'   cells make up its figure of merit;
#' - `figures/fig2b-ensembles.pdf`: where each allocator places change, and the figure of merit and
#'   Brier skill of single realisations and ensembles.
#'
#' The maps show the window with the most observed change; every score uses the whole domain.

#| label: setup
#| output: false
library(data.table)
library(evolandexp)
library(ggplot2)
library(patchwork)

RES_DIR <- "2026-09-paper-figures/results/fig2"
OUT_DIR <- "2026-09-paper-figures/figures"

# names in the figure: CLUMPY's allocator of single cells is uSAM
UPAM_AVOIDED <- "uPAM, aggregation avoided"
UPAM_ALLOWED <- "uPAM, aggregation allowed"
display_allocator <- function(x) {
  fcase(
    x == "CLUMPY"        , "uSAM"       ,
    x == "uPAM"          , UPAM_AVOIDED ,
    x == "uPAM merging"  , UPAM_ALLOWED ,
    rep(TRUE, length(x)) , x
  )
}
read_result <- function(file, allocator_col = NULL) {
  path <- file.path(RES_DIR, file)
  result <- if (endsWith(file, ".csv")) fread(path) else as.data.table(arrow::read_parquet(path))
  if (!is.null(allocator_col)) {
    set(result, j = allocator_col, value = display_allocator(result[[allocator_col]]))
  }
  result
}

cells <- read_result("cells.parquet")
changes <- read_result("changes.parquet")
scalars <- read_result("scalars.csv")

#' # Style
#'
#' The colors of each group are distinguishable under color vision deficiency; where two are close
#' (CLUE-S and CLUMondo), names and line types tell them apart.

#| label: style
# land cover in conventional hues, stepped in lightness
LULC_COLORS <- c(
  "forest" = "#5AAE61",
  "arable" = "#E8D48B",
  "urban" = "#45434F",
  "lake (fixed)" = "#8EC3E6"
)
# blue: change in the right place; warm: errors
OUTCOME_COLORS <- c(
  "hit" = OKABE_ITO[["blue"]],
  "wrong hit" = OKABE_ITO[["sky_blue"]],
  "miss" = OKABE_ITO[["vermilion"]],
  "false alarm" = OKABE_ITO[["orange"]]
)
ALLOCATOR_COLORS <- c(
  "uSAM" = OKABE_ITO[["blue"]],
  "uPAM, aggregation allowed" = OKABE_ITO[["sky_blue"]],
  "uPAM, aggregation avoided" = "#882255",
  "Dinamica" = OKABE_ITO[["orange"]],
  "CLUE-S" = OKABE_ITO[["green"]],
  "CLUMondo" = OKABE_ITO[["purple"]],
  "rank-and-fill" = OKABE_ITO[["vermilion"]]
)
ALLOCATOR_LINETYPES <- c(
  "observed change" = "22",
  "uSAM" = "solid",
  "uPAM, aggregation allowed" = "solid",
  "uPAM, aggregation avoided" = "44",
  "Dinamica" = "42",
  "CLUE-S" = "11",
  "CLUMondo" = "2212",
  "rank-and-fill" = "73"
)
COL_REFERENCE <- "#9a9a9a"

# allocators implemented in evoland.plus get an asterisk, before the variant
mark_evoland <- function(x) {
  is_evoland <- x %in% c("uSAM", UPAM_ALLOWED, UPAM_AVOIDED, "rank-and-fill")
  ifelse(is_evoland, sub("^([^,]+)", "\\1*", x), x)
}

theme_text <- theme(
  plot.title = element_text(size = 9, face = "bold", hjust = 0, margin = margin(b = 3)),
  plot.subtitle = element_text(size = 7.5, colour = COL_MUTED, margin = margin(b = 4)),
  legend.position = "bottom",
  legend.title = element_blank(),
  legend.key.size = unit(7, "pt"),
  legend.text = element_text(size = 7)
)
theme_blank <- theme_void(base_size = 9) +
  theme_text +
  theme(plot.margin = margin(2, 6, 2, 6))
theme_axes <- theme_minimal(base_size = 9) +
  theme_text +
  theme(
    panel.grid.minor = element_blank(),
    panel.grid.major = element_line(colour = "#e6e6e6", linewidth = 0.3)
  )
annotate_text <- function(x, y, label, size = 2.3, colour = COL_MUTED, ...) {
  annotate("text", x = x, y = y, label = label, size = size, colour = colour, ...)
}

#' # Fig. 2a

#| label: shown-run
# a typical uSAM realisation, whose figure of merit is within 0.005 of the median, and that shows
# every outcome in the window: the one with the most wrong hits there
fom_usam <- read_result("fom.csv", "allocator")[allocator == "uSAM"]
window <- cells[block == TRUE]
n_wrong_hits <- function(run) {
  window[, sum(
    change_outcome(anterior, observed, simulated_map(run, changes, window)) == "wrong hit"
  )]
}
shown <- fom_usam[,
  deviation := abs(figure_of_merit - median(figure_of_merit))
][
  deviation <= 0.005
][,
  wrong_hits_shown := vapply(id_run, n_wrong_hits, integer(1))
][
  order(-wrong_hits_shown, deviation)
][1]
stopifnot("no typical realisation has a wrong hit in the window" = shown[["wrong_hits_shown"]] > 0)
window[,
  `:=`(
    lulc = names(LULC_COLORS)[observed],
    outcome = change_outcome(
      anterior,
      observed,
      simulated_map(shown[["id_run"]], changes, window)
    )
  )
]

#| label: fig2a
#| fig-width: 7.2
#| fig-height: 3.2
# a white halo keeps the black outline visible on dark fills
outline_changed <- function(colour, linewidth) {
  geom_tile(
    data = window[anterior != observed],
    fill = NA,
    colour = colour,
    linewidth = linewidth,
    width = 84,
    height = 84
  )
}
p_observed <-
  ggplot(window, aes(x, y)) +
  geom_tile(aes(fill = lulc), colour = "white", linewidth = 0.15) +
  outline_changed("white", 0.55) +
  outline_changed(COL_INK, 0.28) +
  scale_fill_manual(values = LULC_COLORS, breaks = names(LULC_COLORS)) +
  coord_equal(expand = FALSE) +
  labs(
    title = "(a) Observed land use, period 3",
    subtitle = sprintf(
      "all cells; outline: changed since period 2\n%1$d \u00d7 %1$d window of the domain",
      scalars[["n_window"]]
    )
  ) +
  theme_blank +
  guides(fill = guide_legend(nrow = 2))

p_realisation <-
  ggplot(window, aes(x, y, fill = outcome)) +
  geom_tile(colour = "white", linewidth = 0.15) +
  scale_fill_manual(
    values = c("persistence" = "#f1f0ed", OUTCOME_COLORS),
    breaks = names(OUTCOME_COLORS)
  ) +
  coord_equal(expand = FALSE) +
  labs(
    title = "(b) One realisation",
    subtitle = "random forest, uSAM, a typical draw,\nscored cell by cell"
  ) +
  theme_blank +
  guides(fill = guide_legend(nrow = 2))

# the cells of the shown realisation by outcome, as segments of a bar
segments <-
  shown[, .(
    outcome = factor(names(OUTCOME_COLORS), levels = names(OUTCOME_COLORS)),
    n = c(hits, wrong_hits, misses, false_alarms)
  )][,
    xmax := cumsum(n)
  ][,
    xmin := xmax - n
  ]
n_changed <- segments[, sum(n)]
underline <- function(xend, y) {
  annotate("segment", x = 0, xend = xend, y = y, colour = COL_INK, linewidth = 0.5)
}
p_fom <-
  ggplot(segments) +
  geom_rect(
    aes(xmin = xmin, xmax = xmax, ymin = 0.1, ymax = 0.7, fill = outcome),
    colour = "white",
    linewidth = 0.4
  ) +
  # at alternating heights, so that the labels of narrow segments don't overlap
  geom_text(
    aes(
      x = (xmin + xmax) / 2,
      y = rep_len(c(1, 1.25), length(outcome)),
      label = paste0(outcome, "\n", n)
    ),
    size = 2.4,
    colour = "#333333",
    lineheight = 1
  ) +
  underline(shown[["hits"]], y = -0.35) +
  annotate_text(0, -0.2, "hits", size = 2.5, colour = "black", hjust = 0) +
  underline(n_changed, y = -0.7) +
  annotate_text(
    0,
    -0.55,
    "all changed cells, observed or simulated",
    size = 2.5,
    colour = "black",
    hjust = 0
  ) +
  annotate_text(
    0,
    -1.22,
    shown[, sprintf(
      "FoM = hits / all changed cells\n        = %d / %d = %.2f",
      hits,
      n_changed,
      figure_of_merit
    )],
    size = 2.5,
    colour = "black",
    hjust = 0
  ) +
  scale_fill_manual(values = OUTCOME_COLORS, guide = "none") +
  scale_x_continuous(expand = expansion(mult = c(0.01, 0.02))) +
  scale_y_continuous(limits = c(-1.45, 2.0)) +
  labs(
    title = "(c) Figure of merit",
    subtitle = "cells of the whole domain by outcome;\npersistent cells do not count"
  ) +
  theme_blank

fig2a <- p_observed + p_realisation + p_fom + plot_layout(widths = c(1, 1, 1.15))
ggsave(file.path(OUT_DIR, "fig2a-fom.pdf"), fig2a, width = 7.2, height = 3.2)
fig2a

#' # Fig. 2b

#| label: placement
cdf <- read_result("cdf.csv", "what")[what %in% names(ALLOCATOR_LINETYPES)]
CURVE_COLORS <- c("observed change" = COL_INK, ALLOCATOR_COLORS)
p_placement <-
  ggplot(cdf, aes(x)) +
  geom_abline(
    slope = 1,
    intercept = 0,
    colour = COL_REFERENCE,
    linewidth = 0.4,
    linetype = "22"
  ) +
  annotate_text(0.62, 0.62, "random placement", angle = 45, vjust = -0.4) +
  geom_ribbon(
    data = cdf[!is.na(lo)],
    aes(ymin = lo, ymax = hi, fill = what),
    alpha = 0.18,
    show.legend = FALSE
  ) +
  geom_line(
    data = cdf[what != "observed change"][, what := factor(what, levels = names(CURVE_COLORS))],
    aes(y = med, colour = what, linetype = what),
    linewidth = 0.6
  ) +
  # last and thin, so that the curves under it stay visible
  geom_line(
    data = cdf[what == "observed change"],
    aes(y = med, colour = what, linetype = what),
    linewidth = 0.55
  ) +
  scale_fill_manual(values = ALLOCATOR_COLORS, guide = "none") +
  scale_colour_manual(
    values = CURVE_COLORS,
    breaks = names(CURVE_COLORS),
    labels = mark_evoland(names(CURVE_COLORS))
  ) +
  scale_linetype_manual(
    values = ALLOCATOR_LINETYPES,
    breaks = names(CURVE_COLORS),
    labels = mark_evoland(names(CURVE_COLORS))
  ) +
  scale_x_continuous(labels = \(share) paste0(share * 100, " %"), expand = c(0, 0)) +
  scale_y_continuous(expand = c(0, 0)) +
  labs(
    title = "(a) Where change is placed",
    subtitle = "changed cells by true probability;\nline: median, band: 5 to 95 % of realisations",
    x = "percentile among candidate cells",
    y = "cumulative share of change"
  ) +
  theme_axes +
  theme(aspect.ratio = 1) +
  guides(
    colour = guide_legend(order = 1, nrow = 2, byrow = TRUE, override.aes = list(linewidth = 0.7)),
    linetype = guide_legend(order = 1, nrow = 2, byrow = TRUE)
  )

#| label: scores
# skill against the uniform forecast
brier <- read_result("brier.csv", "learner")
brier_uniform <- brier[forecast == "uniform forecast", brier]
skill_potentials <- brier[forecast == "adjusted potentials", skill]
skill_truth <- brier[forecast == "true probabilities", skill]

single_maps <- read_result("metrics-per-run.csv", "allocator")[
  allocator != "observed",
  .(allocator, fom = figure_of_merit, skill = 1 - brier / brier_uniform)
]
realisations <- single_maps[allocator != "rank-and-fill"]
rank_and_fill <- single_maps[allocator == "rank-and-fill"]
ensembles <- read_result("fom-ensemble.csv", "allocator")[
  brier[forecast == "ensemble frequency (fair)"],
  on = c(allocator = "learner"),
  .(allocator, fom = figure_of_merit, skill = i.skill)
]
markers <- rbind(ensembles, rank_and_fill)

# uSAM and uPAM score about alike, so their labels go above the reference lines, with a leader
marker_labels <- rowwiseDT(
  allocator=      , x=    , y=    , hjust= , has_leader= ,
  "uSAM"          , 0.150 ,  0.38 ,    0.5 , TRUE        ,
  UPAM_AVOIDED    , 0.075 ,  0.38 ,    0.5 , TRUE        ,
  UPAM_ALLOWED    , 0.205 ,  0.29 ,    0.5 , TRUE        ,
  "Dinamica"      , 0.139 ,  0.06 ,    0   , FALSE       ,
  "CLUE-S"        , 0.133 , -0.124,    0   , FALSE       ,
  "CLUMondo"      , 0.154 , -0.289,    0   , FALSE       ,
  "rank-and-fill" , 0.194 , -0.39 ,    0.5 , FALSE
)[markers, on = "allocator"]

REALISATION <- glue::glue("single realisation ({scalars[['n_realisations']]} per allocator)")
MAP_SHAPES <- setNames(c(16, 21, 23), c(REALISATION, "ensemble", "deterministic map"))

reference_line <- function(yintercept, label, linetype, vjust) {
  list(
    geom_hline(
      yintercept = yintercept,
      colour = COL_REFERENCE,
      linewidth = 0.4,
      linetype = linetype
    ),
    annotate_text(0.003, yintercept, label, hjust = 0, vjust = vjust)
  )
}

set.seed(7) # the jitter
p_scores <-
  ggplot(mapping = aes(fom, skill)) +
  geom_vline(
    xintercept = scalars[["fom_null"]],
    colour = COL_REFERENCE,
    linewidth = 0.4,
    linetype = "22"
  ) +
  annotate_text(
    scalars[["fom_null"]],
    -0.83,
    "FoM null: random placement",
    angle = 90,
    hjust = 0,
    vjust = -0.5
  ) +
  geom_hline(yintercept = 0, colour = COL_REFERENCE, linewidth = 0.4) +
  annotate_text(0.267, 0, "Brier null: uniform forecast", hjust = 1, vjust = 1.5) +
  reference_line(skill_potentials, "potentials (no allocation)", "22", vjust = 1.5) +
  reference_line(skill_truth, "true process (maximum)", "11", vjust = -0.5) +
  geom_jitter(
    data = realisations,
    aes(colour = allocator, shape = REALISATION),
    width = 0,
    height = 0.004,
    size = 0.7,
    alpha = 0.45
  ) +
  geom_segment(
    data = marker_labels[has_leader == TRUE],
    aes(x, y - 0.03, xend = fom, yend = skill, colour = allocator),
    linewidth = 0.3
  ) +
  geom_point(
    data = ensembles,
    aes(fill = allocator, shape = "ensemble"),
    size = 2.8,
    colour = COL_INK,
    stroke = 0.5
  ) +
  geom_point(
    data = rank_and_fill,
    aes(fill = allocator, shape = "deterministic map"),
    size = 3,
    colour = COL_INK,
    stroke = 0.5
  ) +
  geom_text(
    data = marker_labels,
    aes(x, y, label = mark_evoland(allocator), colour = allocator, hjust = hjust),
    size = 2.5,
    fontface = "bold"
  ) +
  scale_colour_manual(values = ALLOCATOR_COLORS, guide = "none") +
  scale_fill_manual(values = ALLOCATOR_COLORS, guide = "none") +
  scale_shape_manual(values = MAP_SHAPES, breaks = names(MAP_SHAPES), name = NULL) +
  scale_x_continuous(limits = c(0, 0.27), breaks = seq(0, 0.25, 0.05), expand = c(0, 0)) +
  scale_y_continuous(limits = c(-0.85, 0.44), breaks = seq(-0.8, 0.4, 0.2), expand = c(0, 0)) +
  coord_cartesian(clip = "off") +
  labs(
    title = "(b) Single maps vs. ensembles",
    subtitle = "an ensemble is scored by the frequency of change\nover its realisations",
    x = "figure of merit",
    y = "Brier skill"
  ) +
  theme_axes +
  guides(
    shape = guide_legend(
      order = 2,
      ncol = 1,
      override.aes = list(
        fill = COL_REFERENCE,
        colour = c(COL_REFERENCE, COL_INK, COL_INK),
        size = c(1, 2.8, 3),
        alpha = 1
      )
    )
  )

#| label: fig2b
#| fig-width: 7.2
#| fig-height: 3.9
fig2b <- (p_placement +
  p_scores +
  plot_layout(widths = c(1, 1.35), guides = "collect") &
  theme(legend.position = "bottom", legend.box = "horizontal")) +
  plot_annotation(
    caption = "* as implemented in evoland.plus",
    theme = theme(plot.caption = element_text(size = 8, hjust = 0.5, face = "bold"))
  )
ggsave(file.path(OUT_DIR, "fig2b-ensembles.pdf"), fig2b, width = 7.2, height = 3.9)
fig2b
