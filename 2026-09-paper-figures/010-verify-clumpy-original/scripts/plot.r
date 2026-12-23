# p_e-style plot: cumulative share of change against the percentile of the probability among the
# candidate cells (left) and the gap of each median curve to its own mono-pixel / uSAM reference
# (right). Original clumpy (2022 commit) solid, repaired clumpy (monorepo HEAD + REPAIR) dotted,
# evoland.plus dashed. Threshold 0.01 runs (the 100-realisation sets).
# Environment: CMP_ORIG (reads cdfs.rds from analyse.r, writes p_e-clumpy-orig-cmp.png there).
suppressMessages({library(data.table); library(ggplot2); library(patchwork)})
O <- Sys.getenv("CMP_ORIG"); stopifnot(nzchar(O))
x <- readRDS(file.path(O, "cdfs.rds")); cdfs <- x$cdfs
lab <- function(impl, what) paste(impl, what)
v_r <- c(
  "original mono-rangerpot" = "uSAM / mono-pixel", "original upam-avoid-t0.01-rangerpot" = "uPAM, avoid ON",
  "original upam-merge-t0.01-rangerpot" = "uPAM, avoid OFF",
  "repaired mono-rangerpot" = "uSAM / mono-pixel", "repaired upam-avoid-t0.01-rangerpot" = "uPAM, avoid ON",
  "repaired upam-merge-t0.01-rangerpot" = "uPAM, avoid OFF",
  "evo08-usam-ranger" = "uSAM / mono-pixel", "evo08-upam-ranger" = "uPAM, avoid ON", "evo1067-merge-ranger" = "uPAM, avoid OFF")
v_c <- c(
  "original mono" = "uSAM / mono-pixel", "original upam-avoid-t0.01" = "uPAM, avoid ON", "original upam-merge-t0.01" = "uPAM, avoid OFF",
  "repaired mono" = "uSAM / mono-pixel", "repaired upam-avoid-t0.01" = "uPAM, avoid ON", "repaired upam-merge-t0.01" = "uPAM, avoid OFF",
  "evo08-usam-clumpy" = "uSAM / mono-pixel", "evo08-upam-clumpy" = "uPAM, avoid ON", "evo1067-merge-clumpy" = "uPAM, avoid OFF")
impl_of <- function(v) ifelse(grepl("^original", v), "clumpy original (d398ffd)",
  ifelse(grepl("^repaired", v), "clumpy repaired (HEAD + REPAIR)", ifelse(grepl("^evo08", v), "evoland 08bc07f", "evoland 1067810")))
impl_lv <- c("clumpy original (d398ffd)", "clumpy repaired (HEAD + REPAIR)", "evoland 08bc07f", "evoland 1067810")
cols <- c("uSAM / mono-pixel" = "#1a1a1a", "uPAM, avoid ON" = "#c0392b", "uPAM, avoid OFF" = "#2471a3")
lts <- setNames(c("solid", "11", "42", "4212"), impl_lv)
lws <- setNames(c(0.9, 0.6, 0.5, 0.5), impl_lv)
prep <- function(vs) {
  vs <- vs[names(vs) %in% unique(cdfs$variant)]
  d <- cdfs[variant %in% names(vs)][, .(true = median(cdf_true), pot = median(cdf_pot)), by = .(variant, x)]
  d[, `:=`(method = factor(vs[variant], levels = names(cols)), impl = factor(impl_of(variant), levels = impl_lv))]
  ref <- d[method == "uSAM / mono-pixel", .(impl2 = ifelse(impl == "evoland 1067810", "evoland 08bc07f", as.character(impl)), x, rt = true, rp = pot)]
  d[, impl2 := ifelse(impl == "evoland 1067810", "evoland 08bc07f", as.character(impl))]
  d[ref, on = .(impl2, x), `:=`(d_true = true - i.rt, d_pot = pot - i.rp)]
  d
}
d_r <- prep(v_r); d_c <- prep(v_c)
th <- function(p, title, xl, yl) p + theme_minimal(base_size = 11) +
  scale_colour_manual(values = cols, name = NULL, drop = FALSE) +
  scale_linetype_manual(values = lts, name = NULL, drop = FALSE) + scale_linewidth_manual(values = lws, name = NULL, drop = FALSE) +
  scale_x_continuous(labels = function(v) paste0(v * 100, " %"), expand = c(0, 0)) +
  labs(title = title, x = xl, y = yl) + theme(panel.grid.minor = element_blank(), plot.title = element_text(size = 10))
curve <- function(d, col, title, xl) th(ggplot(d, aes(x, .data[[col]], colour = method, linetype = impl, linewidth = impl, group = variant)) +
  geom_abline(slope = 1, intercept = 0, colour = "#bbbbbb", linetype = "22") + geom_line() +
  coord_cartesian(xlim = c(0.5, 1), ylim = c(0, 1)), title, xl, "cumulative share of change")
diffp <- function(d, col, title, xl) th(ggplot(d, aes(x, .data[[col]], colour = method, linetype = impl, linewidth = impl, group = variant)) +
  geom_hline(yintercept = 0, colour = "#888888") + geom_line(), title, xl, "median CDF minus own uSAM")
xt <- "percentile of the TRUE probability"; xp <- "percentile of the potential used"
p <- (curve(d_r, "true", "(a) ranger potentials: by true probability", xt) |
  diffp(d_r, "d_true", "(b) ranger potentials: gap to own uSAM / mono-pixel, true probability", xt)) /
  (curve(d_r, "pot", "(c) ranger potentials: by the potentials used", xp) |
    diffp(d_r, "d_pot", "(d) ranger potentials: gap to own uSAM / mono-pixel, potentials used", xp)) /
  (curve(d_c, "pot", "(e) clumpy's own Bayes-eKDE potentials: by the potentials used", xp) |
    diffp(d_c, "d_pot", "(f) clumpy's own Bayes-eKDE potentials: gap to own uSAM / mono-pixel", xp)) +
  plot_layout(guides = "collect") +
  plot_annotation(
    title = "Fig. 2 landscape: original clumpy (2022, d398ffd, unedited) vs repaired clumpy vs evoland.plus",
    subtitle = paste0("medians over 100 realisations; clumpy runs with threshold_update_P_Y = 0.01. Right: curve above 0 = less change in the\n",
      "top percentiles than the mono-pixel/uSAM run of the same implementation on the same potentials")) &
  theme(legend.position = "bottom", legend.box = "vertical") &
  guides(colour = guide_legend(order = 1, override.aes = list(linewidth = 0.8)), linetype = guide_legend(order = 2, keywidth = unit(1.4, "cm")), linewidth = guide_legend(order = 2))
ggsave(file.path(O, "p_e-clumpy-orig-cmp.png"), p, width = 12, height = 15, dpi = 200, bg = "white")
cat("written\n")
