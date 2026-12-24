#' ---
#' title: "Fig. 2 case: how the validation metrics relate (plot)"
#' date: last-modified
#' ---
#'
#' Draws from the results of `020-validation-metrics.r` in `results/fig2/`:
#'
#' - `figures/metric-relations.pdf`: every single-map metric against the share of the map's change
#'   in the top 5 % of the true probabilities;
#' - `figures/metric-agreement.pdf`: the rank correlations between the metrics, and the ensembles
#'   and surfaces as probabilistic forecasts.

#| label: setup
#| output: false
library(data.table)
library(evolandexp)
library(ggplot2)
library(patchwork)

RES_DIR <- "2026-09-paper-figures/results/fig2"
OUT_DIR <- "2026-09-paper-figures/figures"

ALLOCATOR_COLORS <- c(
  "CLUMPY" = OKABE_ITO[["blue"]],
  "uPAM merging" = OKABE_ITO[["sky_blue"]],
  "uPAM" = "#882255",
  "Dinamica" = OKABE_ITO[["orange"]],
  "CLUE-S" = OKABE_ITO[["green"]],
  "CLUMondo" = OKABE_ITO[["purple"]],
  "rank-and-fill" = OKABE_ITO[["vermilion"]]
)
ALLOCATOR_SHAPES <- c(
  "CLUMPY" = 16,
  "uPAM merging" = 1,
  "uPAM" = 2,
  "Dinamica" = 17,
  "CLUE-S" = 15,
  "CLUMondo" = 18,
  "rank-and-fill" = 23
)

per_run <- fread(file.path(RES_DIR, "metrics-per-run.csv"))
maps <- per_run[allocator != "observed"]
top5_observed <- per_run[allocator == "observed", top5_truth]
metrics <- metric_labels()

#| label: relations
#| fig-width: 7.2
#| fig-height: 6
p_relations <-
  maps |>
  melt(
    id.vars = c("id_run", "allocator", "top5_truth"),
    measure.vars = metrics[["metric"]],
    variable.name = "metric"
  ) |>
  _[metrics, on = "metric"] |>
  _[,
    `:=`(
      label = factor(label, levels = metrics[["label"]]),
      allocator = factor(allocator, levels = names(ALLOCATOR_COLORS))
    )
  ] |>
  ggplot(aes(top5_truth, value, colour = allocator, shape = allocator)) +
  geom_vline(xintercept = top5_observed, colour = COL_INK, linewidth = 0.4, linetype = "22") +
  geom_point(size = 1.1, alpha = 0.6) +
  facet_wrap(~label, scales = "free_y", ncol = 3) +
  scale_colour_manual(values = ALLOCATOR_COLORS) +
  scale_shape_manual(values = ALLOCATOR_SHAPES) +
  scale_x_continuous(labels = \(share) paste0(round(share * 100), " %")) +
  labs(
    title = "Single-map metrics against how concentrated the simulated change is",
    subtitle = sprintf(
      "one point per map; dashed: the observed change (%.0f %% in the top 5 %%), where an unbiased allocator of the truth sits",
      100 * top5_observed
    ),
    x = "share of simulated change in the top 5 % of the true probabilities",
    y = NULL
  ) +
  theme_metrics() +
  guides(colour = guide_legend(nrow = 1, override.aes = list(size = 2, alpha = 1)))
ggsave(file.path(OUT_DIR, "metric-relations.pdf"), p_relations, width = 7.2, height = 6)
p_relations

#| label: agreement
#| fig-width: 7.2
#| fig-height: 3.8
p_correlations <-
  plot_metric_correlations(
    maps,
    c(metrics[, setNames(metric, short)], concentration = "top5_truth")
  ) +
  labs(
    title = "(a) Rank correlation between metrics",
    subtitle = "over all maps of the six ensembles and rank-and-fill"
  ) +
  theme(legend.title = element_text(size = 7))

# without skill, the AUC is that of a random ranking and the Brier skill that of the uniform
# forecast
FORECAST_SCORES <- rowwiseDT(
  score=           , label=                   , no_skill= ,
  "auc_transition" , "TOC AUC per transition" , 0.5       ,
  "brier_skill"    , "Brier skill"            , 0
)
forecast_scores <-
  fread(file.path(RES_DIR, "metrics-forecast.csv")) |>
  melt(
    id.vars = "forecast",
    measure.vars = FORECAST_SCORES[["score"]],
    variable.name = "score"
  ) |>
  _[FORECAST_SCORES, on = "score"] |>
  _[, forecast := factor(forecast, levels = rev(unique(forecast)))]
p_forecasts <-
  ggplot(forecast_scores, aes(value, forecast)) +
  geom_vline(
    data = FORECAST_SCORES,
    aes(xintercept = no_skill),
    colour = COL_MUTED,
    linewidth = 0.4,
    linetype = "22"
  ) +
  geom_segment(aes(x = no_skill, xend = value), colour = "#c8c8c8", linewidth = 0.5) +
  geom_point(size = 2.2, colour = COL_INK) +
  facet_wrap(~label, scales = "free_x") +
  scale_x_continuous(breaks = scales::breaks_pretty(n = 3)) +
  labs(
    title = "(b) Ensembles and surfaces as forecasts",
    subtitle = "dashed: no skill; fair Brier score for the ensembles",
    x = NULL,
    y = NULL
  ) +
  theme_metrics()

fig_agreement <- p_correlations + p_forecasts + plot_layout(widths = c(1, 1.25))
ggsave(file.path(OUT_DIR, "metric-agreement.pdf"), fig_agreement, width = 7.2, height = 3.8)
fig_agreement
