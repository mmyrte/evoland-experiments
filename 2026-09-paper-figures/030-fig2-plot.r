#' ---
#' title: "Figure 2: ensembles vs. single maps (plot)"
#' date: last-modified
#' ---
#'
#' Draws Fig. 2 from the results of `010-fig2-ensembles.r` (`results/fig2/`), so the figure can
#' be iterated on without rerunning the allocators. Needs only data.table, arrow, ggplot2 and
#' patchwork. Run from the repository root.
#'
#' Two figures (split after the Overleaf comment of 2026-10-23, "it's overload like this"):
#'
#' - `fig2a-fom.pdf`, conventional validation: the observed map, one realisation scored cell by
#'   cell, and how those cells make up its figure of merit;
#' - `fig2b-ensembles.pdf`, why ensembles: the change frequency of the CLUMPY ensemble, the FoM of
#'   every realisation with each allocator's Brier skill, and where change is placed.
#'
#' Map panels show one n_window x n_window block of the domain, the block with the most observed
#' change; every score uses the whole domain. Each panel keeps its own legend.

#| label: setup
#| output: false
library(data.table)
library(ggplot2)
library(patchwork)

res_dir <- "2026-09-paper-figures/results/fig2"
out_dir <- "2026-09-paper-figures/figures"

cells <- as.data.table(arrow::read_parquet(file.path(res_dir, "cells.parquet")))
runs <- fread(file.path(res_dir, "runs.csv"))
changes <- as.data.table(arrow::read_parquet(file.path(res_dir, "changes.parquet")))
fom <- fread(file.path(res_dir, "fom.csv"))
fom_ensemble <- fread(file.path(res_dir, "fom-ensemble.csv"))
fom_deterministic <- fread(file.path(res_dir, "fom-deterministic.csv"))
cdf <- fread(file.path(res_dir, "cdf.csv"))
scalars <- fread(file.path(res_dir, "scalars.csv"))
n_realisations <- scalars$n_realisations
n_window <- scalars$n_window
fom_null <- scalars$fom_null

# the figures name the allocator, not the package: CLUMPY's single-cell allocator is uSAM. Both
# uPAM ensembles of 010 are shown: with clumpy's default (avoid_aggregation = TRUE), patches of a
# transition may not touch, which on this landscape displaces change from cells of high potential;
# with aggregation allowed, placement is not displaced, but merged patches are no longer
# independent draws of size and elongation (see the README)
upam_avoided <- "uPAM, aggregation avoided"
upam_allowed <- "uPAM, aggregation allowed"
relabel_dt <- function(d, col) {
  d[get(col) == "CLUMPY", (col) := "uSAM"]
  d[get(col) == "uPAM", (col) := upam_avoided]
  d[get(col) == "uPAM merging", (col) := upam_allowed]
  d[]
}
runs <- relabel_dt(runs, "allocator")
fom <- relabel_dt(fom, "allocator")
fom_ensemble <- relabel_dt(fom_ensemble, "allocator")
cdf <- relabel_dt(cdf, "what")
allocator_levels <- c("uSAM", "Dinamica", "CLUE-S", "CLUMondo")

#| label: figure-data
coords_xy <- cells[block == TRUE, .(id_coord, x, y)]
maps <- cells[, .(id_coord, anterior, observed)]

#' A simulated map: the period-2 class, except where `changes.parquet` records a change
simulated_map <- function(run) {
  m <- maps[, .(id_coord, simulated = anterior)]
  m[changes[id_run == run], on = "id_coord", simulated := i.simulated]
  m[]
}

outcome <- function(anterior, observed, simulated) {
  obs_change <- anterior != observed
  sim_change <- anterior != simulated
  fcase(
    obs_change & sim_change & simulated == observed , "hit"         ,
    obs_change & sim_change                         , "wrong hit"   ,
    obs_change                                      , "miss"        ,
    sim_change                                      , "false alarm" ,
    default = "persistence"
  )
}

# the realisation shown: a typical CLUMPY draw (FoM within 0.005 of the ensemble median) that
# also shows every outcome in the map window, wrong hits included, so the FoM panel can be read
# off the map; among those, the one with the most wrong hits in the window
fom_clumpy <- fom[allocator == "uSAM"]
window_ids <- cells[block == TRUE, id_coord]

lulc_names <- c("1" = "forest", "2" = "arable", "3" = "urban", "4" = "lake (fixed)")
panel_lulc <- maps[, .(id_coord, status = lulc_names[as.character(observed)])]
window_wrong_hits <- function(run) {
  d <- maps[simulated_map(run), on = "id_coord"][id_coord %in% window_ids]
  d[, sum(outcome(anterior, observed, simulated) == "wrong hit")]
}
candidates <- fom_clumpy[abs(figure_of_merit - median(figure_of_merit)) <= 0.005]
candidates[, wrong_in_window := vapply(id_run, window_wrong_hits, integer(1))]
shown_run <- candidates[order(
  -wrong_in_window,
  abs(figure_of_merit - median(fom_clumpy$figure_of_merit))
)][1, id_run]
stopifnot(candidates[id_run == shown_run, wrong_in_window] > 0)
panel_draw <- maps[simulated_map(shown_run), on = "id_coord"][,
  .(id_coord, status = outcome(anterior, observed, simulated))
]
clumpy_runs <- runs[allocator == "uSAM", id_run]
panel_freq <- changes[id_run %in% clumpy_runs, .(n = .N), by = id_coord][
  maps[, .(id_coord)],
  on = "id_coord"
][, .(id_coord, p_change = fcoalesce(as.numeric(n), 0) / length(clumpy_runs))]
observed_change_cells <- maps[anterior != observed, .(id_coord)]

#| label: figure
#| fig-width: 7.2
#| fig-height: 7.4
col_surface <- "#f1f0ed"
# land cover as area fills, in conventional hues but stepped in lightness (urban darkest) so the
# classes separate under colour-vision deficiencies (validated: CVD and normal-vision distances
# >= 15 on all pairs); kept apart from the allocator and outcome hues used in the other panels
lulc_cols <- c(
  "forest" = "#5AAE61",
  "arable" = "#E8D48B",
  "urban" = "#45434F",
  "lake (fixed)" = "#8EC3E6"
)
# outcomes in two hue families (validated, CVD-safe on all pairs): change in the right place is
# blue (dark: right class, light: wrong class), errors are warm (vermilion: miss, orange: false
# alarm)
outcome_cols <- c(
  "persistence" = col_surface,
  "hit" = "#0072B2",
  "wrong hit" = "#56B4E9",
  "miss" = "#D55E00",
  "false alarm" = "#E69F00"
)
seq_blue <- c("#fcfcfb", "#cde2fb", "#86b6ef", "#3987e5", "#1c5cab", "#0d366b")

theme_panel_text <- theme(
  plot.title = element_text(size = 9, face = "bold", hjust = 0, margin = margin(b = 3)),
  plot.subtitle = element_text(size = 7.5, colour = "#555555", margin = margin(b = 4)),
  legend.position = "bottom",
  legend.title = element_blank(),
  legend.key.size = unit(7, "pt"),
  legend.text = element_text(size = 7)
)
theme_map <- theme_void(base_size = 9) +
  theme_panel_text +
  theme(plot.margin = margin(2, 6, 2, 6))
# a white halo under the black outline keeps it visible on dark fills (urban) and light ones
outline <- function() {
  changed <- coords_xy[observed_change_cells, on = "id_coord", nomatch = NULL]
  list(
    geom_tile(
      data = changed,
      aes(x, y),
      fill = NA,
      colour = "white",
      linewidth = 0.55,
      width = 84,
      height = 84,
      inherit.aes = FALSE
    ),
    geom_tile(
      data = changed,
      aes(x, y),
      fill = NA,
      colour = "#1a1a1a",
      linewidth = 0.28,
      width = 84,
      height = 84,
      inherit.aes = FALSE
    )
  )
}

p_a <- ggplot(coords_xy[panel_lulc, on = "id_coord", nomatch = NULL], aes(x, y, fill = status)) +
  geom_tile(colour = "white", linewidth = 0.15) +
  outline() +
  scale_fill_manual(values = lulc_cols, breaks = names(lulc_cols)) +
  coord_equal(expand = FALSE) +
  labs(
    title = "(a) Observed land use, period 3",
    subtitle = sprintf(
      "all cells; outline: changed since period 2\n%d \u00d7 %d window of the domain",
      n_window,
      n_window
    )
  ) +
  theme_map +
  guides(fill = guide_legend(nrow = 2))

p_b <- ggplot(coords_xy[panel_draw, on = "id_coord", nomatch = NULL], aes(x, y, fill = status)) +
  geom_tile(colour = "white", linewidth = 0.15) +
  scale_fill_manual(
    values = outcome_cols,
    breaks = intersect(names(outcome_cols)[-1], unique(panel_draw$status))
  ) +
  coord_equal(expand = FALSE) +
  labs(
    title = "(b) One realisation",
    subtitle = "random forest, uSAM, a typical draw,\nscored cell by cell"
  ) +
  theme_map +
  guides(fill = guide_legend(nrow = 2))

p_c <- ggplot(coords_xy[panel_freq, on = "id_coord", nomatch = NULL], aes(x, y)) +
  geom_tile(aes(fill = p_change), colour = "white", linewidth = 0.15) +
  outline() +
  scale_fill_gradientn(
    colours = seq_blue,
    limits = c(0, 1),
    breaks = c(0, 0.5, 1),
    name = "share of realisations",
    guide = guide_colourbar(title.position = "top", title.hjust = 0.5)
  ) +
  coord_equal(expand = FALSE) +
  labs(
    title = "(a) Change frequency",
    subtitle = "random forest, uSAM ensemble\noutline: observed change"
  ) +
  theme_map +
  theme(
    legend.title = element_text(size = 7),
    legend.key.width = unit(20, "pt"),
    legend.key.height = unit(5, "pt")
  )

# Fig. 2a (c): the realisation's cells by outcome, and the figure of merit computed from them
fom_shown <- fom[id_run == shown_run]
decomp <- data.table(
  status = factor(
    c("hit", "wrong hit", "miss", "false alarm"),
    levels = c("hit", "wrong hit", "miss", "false alarm")
  ),
  n = c(fom_shown$hits, fom_shown$wrong_hits, fom_shown$misses, fom_shown$false_alarms)
)
decomp[, `:=`(xmax = cumsum(n), xmin = cumsum(n) - n)]
total <- decomp[, sum(n)]
p_fom <-
  ggplot(decomp) +
  geom_rect(
    aes(xmin = xmin, xmax = xmax, ymin = 0.1, ymax = 0.7, fill = status),
    colour = "white",
    linewidth = 0.4
  ) +
  # each segment named with its count, alternating in height so narrow segments stay legible
  geom_text(
    aes(
      x = (xmin + xmax) / 2,
      y = ifelse(as.integer(status) %% 2L == 1L, 1, 1.25),
      label = paste0(status, "\n", n)
    ),
    size = 2.4,
    colour = "#333333",
    lineheight = 1
  ) +
  annotate(
    "segment",
    x = 0,
    xend = decomp[status == "hit", xmax],
    y = -0.35,
    colour = "#1a1a1a",
    linewidth = 0.5
  ) +
  annotate("text", x = 0, y = -0.2, label = "hits", hjust = 0, size = 2.5) +
  annotate(
    "segment",
    x = 0,
    xend = total,
    y = -0.7,
    colour = "#1a1a1a",
    linewidth = 0.5
  ) +
  annotate(
    "text",
    x = 0,
    y = -0.55,
    label = "all changed cells, observed or simulated",
    hjust = 0,
    size = 2.5
  ) +
  annotate(
    "text",
    x = 0,
    y = -1.22,
    hjust = 0,
    size = 2.5,
    label = sprintf(
      "FoM = hits / all changed cells\n        = %d / %d = %.2f",
      fom_shown$hits,
      total,
      fom_shown$figure_of_merit
    )
  ) +
  # the FoM of random placement is given in the text and caption, not drawn (Overleaf C034)
  scale_fill_manual(values = outcome_cols[-1]) +
  scale_x_continuous(expand = expansion(mult = c(0.01, 0.02))) +
  scale_y_continuous(limits = c(-1.45, 2.0)) +
  labs(
    title = "(c) Figure of merit",
    subtitle = "cells of the whole domain by outcome;\npersistent cells do not count"
  ) +
  theme_void(base_size = 9) +
  theme_panel_text +
  theme(plot.margin = margin(2, 6, 2, 6)) +
  guides(fill = "none") # same colours as (b), whose legend sits next to it

# Fig. 2b: (a) where change is placed, then (b) what that does to the figure of merit of each
# realisation and to the Brier skill of each ensemble, one score on each axis. The
# change-frequency map of an earlier version is gone: the argument does not need it.
#
# Okabe-Ito, in the same order as the metric figures (030-metric-relations-plot.r), so each
# allocator keeps its colour across the paper; uPAM with aggregation allowed in the light blue of
# uSAM's family, with aggregation avoided in Tol's wine, which passes the palette validator against
# all the others. CLUE-S and CLUMondo are only 7.6 apart under deuteranopia (validator floor 6-8):
# (b) names its markers, (a) adds linetypes.
allocator_cols <- c(
  "uSAM" = "#0072B2",
  "uPAM, aggregation allowed" = "#56B4E9",
  "uPAM, aggregation avoided" = "#882255",
  "Dinamica" = "#E69F00",
  "CLUE-S" = "#009E73",
  "CLUMondo" = "#CC79A7",
  "rank-and-fill" = "#D55E00"
)
# allocators implemented in evoland.plus, marked with an asterisk (Overleaf C035); Dinamica EGO is
# driven through evoland.plus but not implemented in it
evoland_allocators <- c("uSAM", upam_allowed, upam_avoided, "rank-and-fill")
# the asterisk goes on the allocator's name, before a variant ("uPAM*, aggregation avoided")
display_name <- function(x) ifelse(x %in% evoland_allocators, sub("^([^,]+)", "\\1*", x), x)
allocator_linetypes <- c(
  "observed change" = "22",
  "uSAM" = "solid",
  "uPAM, aggregation allowed" = "solid",
  "uPAM, aggregation avoided" = "44",
  "Dinamica" = "42",
  "CLUE-S" = "11",
  "CLUMondo" = "2212",
  "rank-and-fill" = "73"
)
# rows: the stochastic allocators a little apart, the (near-)deterministic ones close together
# (names(row_y) also selects which allocators the scatter shows)
row_y <- c(
  "uSAM" = 5.0,
  "uPAM, aggregation allowed" = 4.5,
  "uPAM, aggregation avoided" = 4.1,
  "Dinamica" = 3.6,
  "CLUE-S" = 2.5,
  "CLUMondo" = 2.0,
  "rank-and-fill" = 1.5
)
y_lim <- c(1.1, 5.9)
fom <- fom[allocator %in% names(row_y)]
fom_ensemble <- fom_ensemble[allocator %in% names(row_y)]
fom[, y := row_y[as.character(allocator)]]
fom_ensemble[, y := row_y[as.character(allocator)]]
fom_deterministic[, y := row_y[["rank-and-fill"]]]

# the Brier skill of each ensemble frequency (of the single map for rank-and-fill), against the
# uniform forecast; the references as vertical lines, like the FoM nulls: the null model, the
# uniform forecast itself (skill 0 by definition), and the potentials the allocators sample from
brier <- fread(file.path(res_dir, "brier.csv"))
brier <- relabel_dt(brier, "learner")
skill <- rbind(
  brier[forecast == "ensemble frequency (fair)", .(allocator = learner, skill)],
  brier[
    learner == "random forest" & forecast == "deterministic",
    .(allocator = "rank-and-fill", skill)
  ]
)[allocator %in% names(row_y)]
skill[, y := row_y[allocator]]
skill_potentials <- brier[learner == "random forest" & forecast == "adjusted potentials", skill]
# the true probabilities of the synthetic process: the skill no forecast can exceed here
skill_true <- brier[learner == "reference" & forecast == "true probabilities", skill]

# a reference line, labelled along it from the top (or, where points sit near the top, the bottom)
null_label <- function(x, label, linetype, from = "top") {
  list(
    geom_vline(xintercept = x, colour = "#9a9a9a", linewidth = 0.4, linetype = linetype),
    annotate(
      "text",
      x = x,
      y = if (from == "top") y_lim[2] else y_lim[1],
      label = label,
      angle = 90,
      hjust = if (from == "top") 1 else 0,
      vjust = 1.4,
      size = 2.3,
      colour = "#555555"
    )
  )
}
theme_strip <- theme_minimal(base_size = 9) +
  theme_panel_text +
  theme(
    panel.grid.major.y = element_blank(),
    panel.grid.minor = element_blank(),
    panel.grid.major.x = element_line(colour = "#e6e6e6", linewidth = 0.3)
  )

# (b): one score on each axis. Small dots: every single realisation (its figure of merit, and its
# Brier skill as a 0/1 forecast); large markers: the ensemble (its expected FoM, and the Brier
# skill of its change frequency), joined to the median realisation by an arrow, which is what
# drawing an ensemble instead of one map buys. Rank-and-fill is one map, so one diamond.
brier_uniform <- brier[learner == "reference" & forecast == "uniform forecast", brier]
per_run <- fread(file.path(res_dir, "metrics-per-run.csv"))[!allocator %in% c("observed")]
per_run <- relabel_dt(per_run, "allocator")
per_run[, skill := 1 - brier / brier_uniform]
singles <- per_run[allocator %in% names(row_y) & allocator != "rank-and-fill"]
single_median <- singles[, .(fom = median(figure_of_merit), skill = median(skill)), by = allocator]
ensembles <- fom_ensemble[, .(allocator = as.character(allocator), fom = figure_of_merit)][
  skill[, .(allocator, skill)],
  on = "allocator",
  nomatch = NULL
]
deterministic <- per_run[allocator == "rank-and-fill", .(allocator, fom = figure_of_merit, skill)]
arrows <- single_median[
  ensembles,
  on = "allocator",
  .(allocator, x = fom, y = skill, xend = i.fom, yend = i.skill)
]
# labels next to the markers, placed by ggrepel with short leader lines where markers crowd
labels_dt <- rbind(ensembles, deterministic)

set.seed(7)
p_d <- ggplot() +
  # references: FoM nulls vertical, Brier null and potentials horizontal, labelled along the lines
  geom_vline(xintercept = fom_null, colour = "#9a9a9a", linewidth = 0.4, linetype = "22") +
  annotate(
    "text",
    x = fom_null,
    y = -0.83,
    label = "FoM null: random placement",
    angle = 90,
    hjust = 0,
    vjust = -0.5,
    size = 2.3,
    colour = "#555555"
  ) +
  geom_hline(yintercept = 0, colour = "#9a9a9a", linewidth = 0.4) +
  annotate(
    "text",
    x = 0.003,
    y = 0,
    label = "Brier null: uniform forecast",
    hjust = 0,
    vjust = -0.5,
    size = 2.3,
    colour = "#555555"
  ) +
  geom_hline(yintercept = skill_potentials, colour = "#9a9a9a", linewidth = 0.4, linetype = "22") +
  annotate(
    "text",
    x = 0.003,
    y = skill_potentials,
    label = "potentials (no allocation)",
    hjust = 0,
    vjust = 1.5,
    size = 2.3,
    colour = "#555555"
  ) +
  geom_hline(yintercept = skill_true, colour = "#9a9a9a", linewidth = 0.4, linetype = "11") +
  annotate(
    "text",
    x = 0.003,
    y = skill_true,
    label = "true process (maximum)",
    hjust = 0,
    vjust = -0.5,
    size = 2.3,
    colour = "#555555"
  ) +
  geom_jitter(
    data = singles,
    aes(figure_of_merit, skill, colour = allocator),
    width = 0,
    height = 0.004,
    size = 0.7,
    alpha = 0.45
  ) +
  geom_segment(
    data = arrows,
    aes(x, y, xend = xend, yend = yend, colour = allocator),
    linewidth = 0.35,
    arrow = grid::arrow(length = unit(3, "pt"), type = "closed")
  ) +
  geom_point(
    data = ensembles,
    aes(fom, skill, fill = allocator, shape = "ensemble"),
    size = 2.8,
    colour = "#1a1a1a",
    stroke = 0.5
  ) +
  geom_point(
    data = deterministic,
    aes(fom, skill, fill = allocator, shape = "single map"),
    size = 3,
    colour = "#1a1a1a",
    stroke = 0.5
  ) +
  ggrepel::geom_text_repel(
    data = labels_dt,
    aes(fom, skill, label = display_name(allocator), colour = allocator),
    # CLUE-S to the right of its marker, clear of uSAM's arrow
    nudge_x = ifelse(labels_dt$allocator == "CLUE-S", 0.02, 0),
    size = 2.5,
    fontface = "bold",
    seed = 3,
    box.padding = 0.35,
    point.padding = 0.3,
    min.segment.length = 0.2,
    segment.size = 0.3,
    max.overlaps = Inf,
    # the reference labels sit on the left; keep the allocator labels to the right of them
    xlim = c(0.085, 0.27),
    ylim = c(-0.75, 0.26)
  ) +
  scale_colour_manual(values = allocator_cols, guide = "none") +
  scale_fill_manual(values = allocator_cols, guide = "none") +
  scale_shape_manual(values = c("ensemble" = 21, "single map" = 23), name = NULL) +
  scale_x_continuous(limits = c(0, 0.27), breaks = seq(0, 0.25, 0.05), expand = c(0, 0)) +
  scale_y_continuous(limits = c(-0.85, 0.27), breaks = seq(-0.8, 0.2, 0.2), expand = c(0, 0)) +
  coord_cartesian(clip = "off") +
  labs(
    title = "(b) Single maps vs. ensembles",
    subtitle = sprintf(
      "small dots: single realisations (n = %d each); markers: ensembles;\narrows: from the median realisation to its ensemble",
      n_realisations
    ),
    x = "figure of merit",
    y = "Brier skill"
  ) +
  theme_minimal(base_size = 9) +
  theme_panel_text +
  theme(
    panel.grid.minor = element_blank(),
    panel.grid.major = element_line(colour = "#e6e6e6", linewidth = 0.3)
  ) +
  guides(shape = guide_legend(order = 2, override.aes = list(fill = "#9a9a9a")))

# (a): colour = allocator; the observed change drawn last as a thin dashed black line, so the
# allocator curves under it stay visible; bands: 5-95 % over realisations
cdf <- cdf[what %in% c("observed change", names(allocator_cols))]
cdf_lines <- cdf[what != "observed change", .(x, cdf = med, what)]
cdf_observed <- cdf[what == "observed change", .(x, cdf = med)]
what_cols <- c("observed change" = "#1a1a1a", allocator_cols)
cdf_lines[, what := factor(what, levels = names(what_cols))]
p_e <- ggplot() +
  geom_abline(slope = 1, intercept = 0, colour = "#9a9a9a", linewidth = 0.4, linetype = "22") +
  annotate(
    "text",
    x = 0.62,
    y = 0.62,
    label = "random placement",
    angle = 45,
    vjust = -0.4,
    size = 2.3,
    colour = "#555555"
  ) +
  geom_ribbon(
    data = cdf[!is.na(lo)],
    aes(x = x, ymin = lo, ymax = hi, fill = what),
    alpha = 0.18,
    show.legend = FALSE
  ) +
  geom_line(data = cdf_lines, aes(x, cdf, colour = what, linetype = what), linewidth = 0.6) +
  geom_line(
    data = cdf_observed,
    aes(x, cdf, colour = "observed change", linetype = "observed change"),
    linewidth = 0.55
  ) +
  scale_fill_manual(values = allocator_cols, guide = "none") +
  scale_colour_manual(
    values = what_cols,
    breaks = names(what_cols),
    labels = display_name(names(what_cols))
  ) +
  scale_linetype_manual(
    values = allocator_linetypes,
    breaks = names(what_cols),
    labels = display_name(names(what_cols))
  ) +
  scale_x_continuous(labels = function(v) paste0(v * 100, " %"), expand = c(0, 0)) +
  scale_y_continuous(expand = c(0, 0)) +
  labs(
    title = "(a) Where change is placed",
    subtitle = "changed cells by true probability;\nline: median, band: 5 to 95 % of realisations",
    x = "percentile among candidate cells",
    y = "cumulative share of change"
  ) +
  theme_minimal(base_size = 9) +
  theme_panel_text +
  theme(
    panel.grid.minor = element_blank(),
    panel.grid.major = element_line(colour = "#e6e6e6", linewidth = 0.3)
  ) +
  theme(aspect.ratio = 1) +
  guides(
    colour = guide_legend(order = 1, nrow = 2, byrow = TRUE, override.aes = list(linewidth = 0.7)),
    linetype = guide_legend(order = 1, nrow = 2, byrow = TRUE)
  )

fig2a <- p_a + p_b + p_fom + plot_layout(widths = c(1, 1, 1.15))
ggsave(file.path(out_dir, "fig2a-fom.pdf"), fig2a, width = 7.2, height = 3.2)

# one legend for both panels, underneath: the colours mean the same allocators in both
# where change is placed first (overconcentration), then what it does to the FoM and to a
# probabilistic score
# the asterisk is explained in the figure itself, under the legend (too easily missed in the caption)
fig2b <- (p_e +
  p_d +
  plot_layout(widths = c(1, 1.35), guides = "collect") &
  theme(legend.position = "bottom", legend.box = "horizontal")) +
  plot_annotation(
    caption = "* as implemented in evoland.plus",
    theme = theme(plot.caption = element_text(size = 8, hjust = 0.5, face = "bold"))
  )
ggsave(file.path(out_dir, "fig2b-ensembles.pdf"), fig2b, width = 7.2, height = 3.9)
fig2a
fig2b
