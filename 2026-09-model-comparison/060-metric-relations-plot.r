#' ---
#' title: "PIE benchmark: how the validation metrics relate (plot)"
#' date: last-modified
#' ---
#'
#' Draws from the results of `051-validation-metrics.r`:
#'
#' - `figures/pie-metric-relations.pdf`: every single-map metric of the crossing against the
#'   allocation bias of the map, the share of its change in the top 5 % of its estimator's
#'   potentials minus the share an unbiased sampler puts there;
#' - `figures/pie-metric-agreement.pdf`: the variance of each metric by estimator and allocator, the
#'   rank correlations between the metrics, and the ensembles and potentials as probabilistic
#'   forecasts.

#| label: setup
#| output: false
library(evolandexp)
library(ggplot2)
library(patchwork)
source("2026-09-model-comparison/common.r")
crossing <- fread(file.path(RESULTS_DIR, "metrics-per-run.csv"))[as_shipped == FALSE][,
  excess := top5_potential - top5_expected
]
forecasts <- fread(file.path(RESULTS_DIR, "metrics-forecast.csv"), encoding = "UTF-8")
shares <- fread(file.path(RESULTS_DIR, "metrics-variance-shares.csv"))
metrics <- metric_labels()

ALLOCATOR_COLORS <- c(
  "CLUMPY" = OKABE_ITO[["blue"]],
  "Dinamica" = OKABE_ITO[["orange"]],
  "greedy" = OKABE_ITO[["vermilion"]],
  "CLUE-S" = OKABE_ITO[["green"]],
  "Ordered" = OKABE_ITO[["sky_blue"]],
  "CLUMondo" = OKABE_ITO[["purple"]]
)
ALLOCATOR_SHAPES <- c(
  "CLUMPY" = 16,
  "Dinamica" = 17,
  "greedy" = 8,
  "CLUE-S" = 15,
  "Ordered" = 5,
  "CLUMondo" = 18
)
COMPONENT_COLORS <- c(
  "estimator" = OKABE_ITO[["blue"]],
  "allocator" = OKABE_ITO[["orange"]],
  "interaction" = OKABE_ITO[["green"]],
  "replicate (stochastic)" = "#c8c8c8"
)
as_allocator <- \(x) factor(x, levels = names(ALLOCATOR_COLORS))

#| label: relations
#| fig-width: 7.2
#| fig-height: 6.2
p_relations <-
  crossing |>
  melt(
    id.vars = c("id_run", "allocator_label", "excess"),
    measure.vars = metrics[["metric"]],
    variable.name = "metric"
  ) |>
  _[metrics, on = "metric"] |>
  _[,
    `:=`(
      label = factor(label, levels = metrics[["label"]]),
      allocator_label = as_allocator(allocator_label)
    )
  ] |>
  ggplot(aes(excess, value, colour = allocator_label, shape = allocator_label)) +
  geom_vline(xintercept = 0, colour = COL_INK, linewidth = 0.4, linetype = "22") +
  geom_point(size = 1, alpha = 0.6) +
  facet_wrap(~label, scales = "free_y", ncol = 3) +
  scale_colour_manual(values = ALLOCATOR_COLORS) +
  scale_shape_manual(values = ALLOCATOR_SHAPES) +
  scale_x_continuous(labels = \(share) paste0(round(share * 100), " pp")) +
  labs(
    title = glue::glue("Single-map metrics against allocation bias, {DATASET} landscape"),
    subtitle = "one point per map, five estimators x six allocators; dashed: an unbiased sampler of the potentials",
    x = "share of change in the top 5 % of the potentials, minus the share an unbiased sampler puts there",
    y = NULL
  ) +
  theme_metrics() +
  guides(colour = guide_legend(nrow = 1, override.aes = list(size = 2, alpha = 1)))
ggsave(file.path(FIGURES_DIR, "pie-metric-relations.pdf"), p_relations, width = 7.2, height = 6.2)
p_relations

#| label: agreement
#| fig-width: 7.2
#| fig-height: 7
p_shares <-
  shares[metrics, on = "metric", nomatch = NULL][,
    `:=`(
      short = factor(short, levels = rev(metrics[["short"]])),
      component = factor(component, levels = names(COMPONENT_COLORS))
    )
  ] |>
  ggplot(aes(share, short, fill = component)) +
  geom_col(width = 0.7, colour = "white", linewidth = 0.4) +
  scale_fill_manual(values = COMPONENT_COLORS) +
  scale_x_continuous(labels = \(share) paste0(share * 100, " %"), expand = c(0, 0)) +
  labs(
    title = "(a) Variance decomposition by metric",
    subtitle = "estimators x stochastic allocators",
    x = NULL,
    y = NULL
  ) +
  theme_metrics() +
  guides(fill = guide_legend(nrow = 2))

p_correlations <-
  plot_metric_correlations(
    crossing,
    c(metrics[, setNames(metric, short)], bias = "excess"),
    text_size = 2.1
  ) +
  labs(
    title = "(b) Rank correlation between metrics",
    subtitle = "over all maps of the crossing"
  )

SCORE_LABELS <- c(
  auc_transition = "TOC AUC, per transition",
  brier_skill = "Brier skill vs. uniform forecast (fair)"
)
long_scores <- function(forecasts) {
  melt(
    forecasts,
    id.vars = c("estimator_label", "allocator_label"),
    measure.vars = names(SCORE_LABELS),
    variable.name = "score"
  )[,
    score := SCORE_LABELS[as.character(score)]
  ][,
    allocator_label := as_allocator(allocator_label)
  ]
}
of_ensembles <- forecasts[kind == "ensemble" & as_shipped == FALSE] |> long_scores()
of_potentials <-
  forecasts[kind == "potentials"][,
    estimator_label := sub(" potentials$", "", forecast)
  ] |>
  long_scores()
p_forecasts <-
  ggplot(of_ensembles, aes(value, estimator_label)) +
  geom_point(
    data = of_potentials,
    aes(shape = "the potentials"),
    colour = COL_INK,
    size = 2.4,
    fill = "white"
  ) +
  geom_point(
    aes(colour = allocator_label, group = allocator_label),
    size = 1.8,
    position = position_dodge(width = 0.6)
  ) +
  facet_wrap(~score, scales = "free_x") +
  scale_colour_manual(values = ALLOCATOR_COLORS) +
  scale_shape_manual(values = c("the potentials" = 21)) +
  labs(
    title = "(c) Ensembles as probabilistic forecasts",
    subtitle = "class frequencies of each ensemble (one map for greedy and Ordered)",
    x = NULL,
    y = NULL
  ) +
  theme_metrics() +
  guides(colour = guide_legend(nrow = 1))

fig_agreement <- (p_shares | p_correlations) /
  p_forecasts +
  plot_layout(heights = c(1, 0.9))
ggsave(
  file.path(FIGURES_DIR, "pie-metric-agreement.pdf"),
  fig_agreement,
  width = 7.2,
  height = 7
)
fig_agreement
