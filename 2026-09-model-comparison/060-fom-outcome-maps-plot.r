#' ---
#' title: "PIE benchmark: figure of merit and outcome maps (plot)"
#' date: last-modified
#' ---
#'
#' Draws from the outputs of `050-compare.r`:
#'
#' - `figures/pie-figure-of-merit.pdf`: the figure of merit of every realisation, per estimator and
#'   allocator;
#' - `figures/pie-outcome-maps.pdf`: the random forest through every allocator, the realisation of
#'   median figure of merit of each, colored by outcome.

#| label: setup
#| output: false
library(evolandexp)
library(ggplot2)
source("2026-09-model-comparison/common.r")
read_result <- \(file) arrow::read_parquet(file.path(RESULTS_DIR, file)) |> as.data.table()
fom <- fread(file.path(FIGURES_DIR, "pie-fom-per-run.csv"))
cells <- read_result("cells.parquet")
changes <- read_result("changes.parquet")

ALLOCATOR_COLORS <- c(
  "CLUMPY" = "#2a78d6",
  "Dinamica" = "#eb6834",
  "greedy" = "#4a3aa7",
  "CLUE-S" = "#1baf7a",
  "Ordered" = "#eda100",
  "CLUMondo" = "#e87ba4"
)
ALLOCATOR_SHAPES <- c(
  "CLUMPY" = 16,
  "Dinamica" = 17,
  "greedy" = 8,
  "CLUE-S" = 15,
  "Ordered" = 18,
  "CLUMondo" = 6
)
OUTCOME_COLORS <- c(
  "persistence (both)" = "#ecebe6",
  "hit" = "#1baf7a",
  "miss" = "#2a78d6",
  "false alarm" = "#e34948",
  "wrong hit" = "#eda100"
)

#| label: fig-fom
#| fig-width: 7
#| fig-height: 5
# rows: the estimators of the crossing, then each tool as shipped; within a row, the allocators
# side by side
fom[, row := paste0(estimator_label, fifelse(as_shipped, ", as shipped", ""))]
rows <- c(ESTIMATORS[["label"]], fom[as_shipped == TRUE, unique(row)])
fom[,
  allocator_label := factor(allocator_key(allocator_label), levels = names(ALLOCATOR_COLORS))
][,
  y := match(row, rows) + (as.integer(allocator_label) - 3.5) * 0.12
]
fom_null <- fom[, mean(figure_of_merit_null)]

fig_fom <-
  ggplot(fom, aes(figure_of_merit, y, colour = allocator_label, shape = allocator_label)) +
  geom_hline(yintercept = seq_along(rows)[-1] - 0.5, colour = "grey90") +
  geom_hline(yintercept = nrow(ESTIMATORS) + 0.5, colour = "grey40") +
  geom_vline(xintercept = fom_null, linetype = 2, colour = "grey40") +
  annotate(
    "text",
    x = fom_null,
    y = 0.45,
    label = "random allocation",
    hjust = 1.05,
    size = 2.8,
    colour = "grey30"
  ) +
  geom_point(size = 1.3) +
  scale_colour_manual(values = ALLOCATOR_COLORS, drop = FALSE) +
  scale_shape_manual(values = ALLOCATOR_SHAPES, drop = FALSE) +
  scale_x_continuous(limits = c(0, NA), expand = expansion(mult = c(0, 0.05))) +
  scale_y_reverse(breaks = seq_along(rows), labels = rows) +
  labs(
    x = glue::glue("Figure of merit, 1991 to 1999 ({N_REALISATIONS} realisations each)"),
    y = NULL,
    colour = "allocator",
    shape = "allocator"
  ) +
  theme_minimal(base_size = 9) +
  theme(
    panel.grid.major.y = element_blank(),
    panel.grid.minor.y = element_blank(),
    legend.position = "bottom"
  )
ggsave(file.path(FIGURES_DIR, "pie-figure-of-merit.pdf"), fig_fom, width = 7, height = 5.5)
fig_fom

#| label: fig-maps
#| fig-width: 9
#| fig-height: 6
shown <- fom[
  estimator_label == "random forest" & as_shipped == FALSE
][
  order(allocator_label, figure_of_merit),
  .SD[ceiling(.N / 2)],
  by = allocator_label
][,
  panel := sprintf("random forest / %s\nFoM %.3f", allocator_label, figure_of_merit)
]
outcomes <- shown[,
  cells[, .(
    x,
    y,
    outcome = change_outcome(anterior, observed, simulated_map(id_run, changes, cells))
  )],
  by = .(panel = factor(panel, levels = panel), id_run)
][,
  outcome := factor(
    sub("^persistence$", "persistence (both)", outcome),
    levels = names(OUTCOME_COLORS)
  )
]
fig_maps <-
  ggplot(outcomes, aes(x, y, fill = outcome)) +
  geom_raster() +
  scale_fill_manual(values = OUTCOME_COLORS, drop = FALSE) +
  facet_wrap(~panel, ncol = 3) +
  coord_equal() +
  labs(fill = NULL) +
  theme_void(base_size = 9) +
  theme(legend.position = "bottom")
ggsave(file.path(FIGURES_DIR, "pie-outcome-maps.pdf"), fig_maps, width = 9, height = 6.4)
fig_maps
