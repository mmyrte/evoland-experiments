#' ---
#' title: "PIE benchmark: paper Fig. 3, the estimator × allocator matrix"
#' date: last-modified
#' ---
#'
#' Draws `figures/fig3-pie-matrix.pdf` from the results of `050-compare.r` and
#' `051-validation-metrics.r`:
#'
#' - (a) the fair Brier skill of every estimator × allocator ensemble, of the potentials before any
#'   allocation (first column), and of each tool as shipped (outlined);
#'   A pairing that did not converge is marked "n/c";
#' - (b) the variance of the Brier score by estimator and allocator.

#| label: setup
#| output: false
library(evolandexp)
library(ggplot2)
library(patchwork)
source("2026-09-model-comparison/common.r")
forecasts <- fread(file.path(RESULTS_DIR, "metrics-forecast.csv"), encoding = "UTF-8")
# the skill of the ensembles over every cell: metrics-forecast.csv leaves out the cells without a
# viable transition, which CLUE-S as shipped changes too
ensemble_skill <- fread(file.path(FIGURES_DIR, "pie-ensemble-brier.csv"), encoding = "UTF-8")
shares <- fread(file.path(RESULTS_DIR, "metrics-variance-shares.csv"))

COL_TEXT <- "#0b0b0b"
# columns: stochastic allocators first, then the (near-)deterministic ones. CLUMPY's patch
# allocator is uPAM.
COLUMN_LABELS <- c(
  "potentials" = "potentials\n(no allocation)",
  "CLUMPY" = "uPAM\n(CLUMPY)",
  "Dinamica" = "Dinamica\nEGO",
  "CLUE-S" = "CLUE-S\n(lulcc)",
  "CLUMondo" = "CLUMondo\n(CLUinPy)",
  "Ordered" = "Ordered\n(lulcc)",
  "greedy" = "rank-and-fill\n(evoland)"
)
SHARE_COLORS <- c(
  "estimator" = "#7b5ea7",
  "allocator" = COL_INK,
  "interaction" = "#8c8c8c",
  "replicate (stochastic)" = "#c9c7bf"
)

#| label: skill
skill <- rbind(
  forecasts[
    ensemble_skill,
    on = c(forecast = "ensemble"),
    brier_skill := i.brier_fair_skill
  ][
    kind == "ensemble",
    .(estimator_label, allocator = allocator_key(allocator_label), as_shipped, brier_skill)
  ],
  forecasts[
    kind == "potentials",
    .(
      estimator_label = sub(" potentials$", "", forecast),
      allocator = "potentials",
      as_shipped = FALSE,
      brier_skill
    )
  ]
)[,
  row := paste0(estimator_label, fifelse(as_shipped, " (as shipped)", ""))
]
rows <- c(ESTIMATORS[["label"]], skill[as_shipped == TRUE, unique(row)])
skill[,
  `:=`(
    row = factor(row, levels = rev(rows)),
    allocator = factor(allocator, levels = names(COLUMN_LABELS)),
    # + 0 turns -0 into 0
    label = sprintf("%+.2f", round(brier_skill, 2) + 0)
  )
]

# pairings an external allocator could not solve
unsolved <- not_converged()[
  ESTIMATORS,
  on = "estimator",
  nomatch = NULL
][
  ALLOCATORS,
  on = "allocator",
  .(row = label, allocator = i.label),
  nomatch = NULL
]

#| label: fig3
#| fig-width: 8.6
#| fig-height: 4.6
theme_panel <- theme_minimal(base_size = 9) +
  theme(
    panel.grid = element_blank(),
    plot.title.position = "plot",
    plot.title = element_text(face = "bold", size = 9),
    legend.position = "bottom",
    legend.text = element_text(size = 7)
  )

y_top <- length(rows)
y_crossing <- y_top - nrow(ESTIMATORS) + 0.5
p_skill <-
  ggplot(skill, aes(allocator, row)) +
  geom_tile(aes(fill = brier_skill), width = 0.96, height = 0.92) +
  geom_tile(
    data = skill[as_shipped == TRUE],
    fill = NA,
    colour = COL_TEXT,
    linewidth = 0.6,
    width = 0.96,
    height = 0.92
  ) +
  geom_text(
    aes(label = label, colour = brier_skill < -0.4),
    size = 2.5,
    lineheight = 0.9,
    show.legend = FALSE
  ) +
  geom_text(data = unsolved, aes(label = "n/c"), size = 2.5, colour = COL_MUTED) +
  # the crossing above, the tools as shipped below
  geom_hline(yintercept = y_crossing, linewidth = 0.3) +
  annotate(
    "segment",
    x = c(1.5, 3.5),
    xend = c(1.5, 3.5),
    y = y_crossing,
    yend = y_top + 1.3,
    linewidth = 0.3,
    colour = COL_MUTED
  ) +
  annotate(
    "text",
    x = c(2.5, 5.5),
    y = y_top + 1.05,
    label = c("stochastic", "deterministic or near-deterministic"),
    size = 2.6,
    colour = COL_MUTED
  ) +
  # centered on 0; cells beyond the limits keep their numbers
  scale_fill_gradient2(
    low = "#b2182b",
    mid = "#f7f7f7",
    high = "#2166ac",
    midpoint = 0,
    limits = c(-0.6, 0.2),
    oob = scales::squish,
    breaks = c(-0.6, -0.3, 0, 0.2),
    labels = c("-0.6 or less", "-0.3", "0", "0.2 or more"),
    name = "fair Brier skill",
    guide = guide_colourbar(title.position = "top", title.hjust = 0.5)
  ) +
  scale_colour_manual(values = c(`FALSE` = COL_TEXT, `TRUE` = "white")) +
  scale_x_discrete(position = "top", labels = COLUMN_LABELS, drop = FALSE) +
  scale_y_discrete(expand = expansion(add = c(0.5, 1.4))) +
  coord_cartesian(clip = "off") +
  labs(
    title = "(a) Fair Brier skill of each ensemble",
    subtitle = "skill relative to knowing only the quantities of change: above 0 better, below 0 worse; rows: estimators, columns: allocators",
    x = NULL,
    y = NULL
  ) +
  theme_panel +
  theme(
    plot.subtitle = element_text(size = 7.5, colour = COL_MUTED),
    legend.title = element_text(size = 7.5),
    legend.key.height = unit(5, "pt"),
    legend.key.width = unit(28, "pt")
  )

brier_shares <- shares[metric == "brier"][,
  component := factor(component, levels = rev(names(SHARE_COLORS)))
]
p_shares <-
  ggplot(brier_shares, aes(x = "Brier\nscore", y = share, fill = component)) +
  geom_col(width = 0.62, colour = "white") +
  geom_text(
    data = brier_shares[share >= 0.06],
    aes(label = sprintf("%.0f %%", 100 * share)),
    position = position_stack(vjust = 0.5),
    size = 2.5,
    colour = "white"
  ) +
  scale_fill_manual(values = SHARE_COLORS, breaks = names(SHARE_COLORS), name = NULL) +
  scale_y_continuous(labels = scales::percent, limits = c(0, 1 + 1e-6), expand = expansion(0)) +
  labs(title = "(b) Variance of the\nBrier score due to", x = NULL, y = NULL) +
  theme_panel +
  theme(legend.direction = "vertical", legend.key.size = unit(7, "pt"))

fig3 <- p_skill + p_shares + plot_layout(widths = c(5, 0.8))
ggsave(file.path(FIGURES_DIR, "fig3-pie-matrix.pdf"), fig3, width = 8.6, height = 4.6)
fig3
