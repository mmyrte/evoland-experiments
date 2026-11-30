# Placement metrics of the original clumpy (2022 commit) and of the repaired clumpy (HEAD of the
# monorepo + REPAIR changes), as 010-fig2-ensembles.r (chunk `bias`) computes them, against the
# true probabilities and against the potentials each allocator was given.
#
# Environment:
#   CMP_DATA      exported Fig. 2 landscape (landscape.csv, transitions.csv, truth.csv,
#                 ranger-potentials.csv)
#   CMP_ORIG      output dir of the original's runs (orig-changes.csv, orig-stats.csv,
#                 clumpy-potentials-orig.csv); the tables are written here
#   CMP_REPAIRED  output dir of the earlier repaired-clumpy comparison (clumpy-changes.csv,
#                 clumpy-stats.csv, clumpy-potentials.csv, evo_*.rds); optional
suppressMessages(library(data.table))
D <- Sys.getenv("CMP_DATA"); O <- Sys.getenv("CMP_ORIG"); R <- Sys.getenv("CMP_REPAIRED")
stopifnot(nzchar(D), nzchar(O))
set.seed(1)
land <- fread(file.path(D, "landscape.csv"))[order(cell)]
tr <- fread(file.path(D, "transitions.csv"))
truth <- fread(file.path(D, "truth.csv"))
rank_grid <- seq(0, 1, by = 0.005)

truth_rank <- truth[, .(cell, rank = frank(q, ties.method = "average") / .N), by = .(from, to)]
pot_rank <- function(P) {
  g <- truth[, .(cell, from, to)][P, on = .(cell, from, to), p := i.p][is.na(p), p := 0]
  g[, .(cell, p, rank = frank(p, ties.method = "average") / .N), by = .(from, to)]
}
pots <- list(
  ranger = fread(file.path(D, "ranger-potentials.csv"))[tr, on = "id_trans", `:=`(from = i.from, to = i.to)][, .(from, to, cell, p = value)],
  orig = fread(file.path(O, "clumpy-potentials-orig.csv"))
)
has_rep <- nzchar(R) && file.exists(file.path(R, "clumpy-changes.csv"))
if (has_rep) pots$repaired <- fread(file.path(R, "clumpy-potentials.csv"))
pot_ranks <- lapply(pots, pot_rank)

ens <- list()
add <- function(name, potentials, reference, ch, impl, variant) {
  ens[[name]] <<- list(potentials = potentials, reference = reference, impl = impl, variant = variant,
    ch = ch[land[, .(cell, from = lulc2)], on = "cell", nomatch = NULL][from != post])
}
add_clumpy <- function(cc, impl, own_pot, keep = NULL) {
  for (v in unique(cc$variant)) {
    if (!is.null(keep) && !v %in% keep) next
    rp <- grepl("-rangerpot$", v)
    add(paste(impl, v), if (rp) "ranger" else own_pot,
      paste(impl, if (rp) "mono-rangerpot" else "mono"), cc[variant == v, .(run = seed, cell, post)], impl, v)
  }
}
oc <- fread(file.path(O, "orig-changes.csv"))
add_clumpy(oc, "original", "orig")
if (has_rep) {
  rc <- fread(file.path(R, "clumpy-changes.csv"))
  add_clumpy(rc, "repaired", "repaired", keep = unique(oc$variant))
  for (f in list.files(R, "^evo_evo(08-u[sp]am|1067-merge)-(clumpy|ranger)\\.rds$", full.names = TRUE)) {
    x <- readRDS(f)
    tag <- sub("^evo_(.*)\\.rds$", "\\1", basename(f))
    pot <- if (grepl("ranger", tag)) "ranger" else "repaired"
    ch <- rbindlist(lapply(seq_len(nrow(x$posts)), function(i) data.table(run = x$seeds[i], cell = 1:8100, post = x$posts[i, ])))
    add(tag, pot, paste0("evo08-usam-", sub("^.*-", "", tag)), ch, "evoland", tag)
  }
}

per_run <- list(); cdfs <- list(); qty <- list()
for (nm in names(ens)) {
  e <- ens[[nm]]
  ch <- copy(e$ch)
  ch[truth_rank, on = .(cell, from, post = to), rank_true := i.rank]
  ch[pot_ranks[[e$potentials]], on = .(cell, from, post = to), rank_pot := i.rank]
  per_run[[nm]] <- ch[, .(n_changed = .N,
    share_top5_true = mean(rank_true > 0.95), share_top5_pot = mean(rank_pot > 0.95)), by = run][, variant := nm]
  cdfs[[nm]] <- ch[, .(x = rank_grid, cdf_true = ecdf(rank_true)(rank_grid), cdf_pot = ecdf(rank_pot)(rank_grid)), by = run][, variant := nm]
  qty[[nm]] <- ch[, .N, by = .(run, from, to = post)][, .(allocated = mean(N)), by = .(from, to)][, variant := nm]
}
per_run <- rbindlist(per_run); cdfs <- rbindlist(cdfs); qty <- rbindlist(qty)
gap <- function(nm, ref, what) {
  a <- cdfs[variant == nm]; b <- cdfs[variant == ref]
  ra <- unique(a$run); rb <- unique(b$run)
  g <- function(ia, ib) {
    ma <- a[run %in% ia, median(get(what)), by = x]$V1
    mb <- b[run %in% ib, median(get(what)), by = x]$V1
    d <- ma - mb; d[which.max(abs(d))]
  }
  c(g(ra, rb), sd(replicate(100, g(sample(ra, replace = TRUE), sample(rb, replace = TRUE)))))
}
se <- function(x) sd(x) / sqrt(length(x))
tab <- per_run[, .(n_real = .N,
  top5_true = mean(share_top5_true), top5_true_se = se(share_top5_true),
  top5_pot = mean(share_top5_pot), top5_pot_se = se(share_top5_pot),
  n_changed = mean(n_changed)), by = variant]
tab[, `:=`(impl = vapply(variant, function(v) ens[[v]]$impl, ""), run_variant = vapply(variant, function(v) ens[[v]]$variant, ""),
  potentials = vapply(variant, function(v) ens[[v]]$potentials, ""), reference = vapply(variant, function(v) ens[[v]]$reference, ""))]
for (i in seq_len(nrow(tab))) {
  ref <- tab$reference[i]
  if (!ref %in% names(ens) || ref == tab$variant[i]) next
  gt <- gap(tab$variant[i], ref, "cdf_true"); gp <- gap(tab$variant[i], ref, "cdf_pot")
  pr <- per_run[variant == tab$variant[i]]; rr <- per_run[variant == ref]
  set(tab, i, c("d_top5_true", "d_top5_true_se", "d_top5_pot", "d_top5_pot_se", "cdf_gap_true", "cdf_gap_true_se", "cdf_gap_pot", "cdf_gap_pot_se"), list(
    mean(pr$share_top5_true) - mean(rr$share_top5_true), sqrt(se(pr$share_top5_true)^2 + se(rr$share_top5_true)^2),
    mean(pr$share_top5_pot) - mean(rr$share_top5_pot), sqrt(se(pr$share_top5_pot)^2 + se(rr$share_top5_pot)^2),
    gt[1], gt[2], gp[1], gp[2]))
}
qw <- dcast(qty, variant ~ paste0("q", from, to), value.var = "allocated")
tab <- qw[tab, on = "variant"]
tab[, quota_short := (q12 + q13 + q21 + q23) / sum(tr$quota) - 1]
setcolorder(tab, c("impl", "run_variant", "potentials", "n_real"))
# original against repaired, variant by variant
cmp <- NULL
if (has_rep) {
  a <- tab[impl == "original"]; b <- tab[impl == "repaired"]
  cmp <- a[b, on = "run_variant", nomatch = NULL, .(variant = run_variant, n_orig = n_real, n_rep = i.n_real,
    top5_true_orig = top5_true, top5_true_rep = i.top5_true, diff_top5_true = top5_true - i.top5_true,
    z_top5_true = (top5_true - i.top5_true) / sqrt(top5_true_se^2 + i.top5_true_se^2),
    top5_pot_orig = top5_pot, top5_pot_rep = i.top5_pot, diff_top5_pot = top5_pot - i.top5_pot,
    z_top5_pot = (top5_pot - i.top5_pot) / sqrt(top5_pot_se^2 + i.top5_pot_se^2),
    d_top5_true_orig = d_top5_true, d_top5_true_rep = i.d_top5_true,
    z_d_true = (d_top5_true - i.d_top5_true) / sqrt(d_top5_true_se^2 + i.d_top5_true_se^2),
    d_top5_pot_orig = d_top5_pot, d_top5_pot_rep = i.d_top5_pot,
    z_d_pot = (d_top5_pot - i.d_top5_pot) / sqrt(d_top5_pot_se^2 + i.d_top5_pot_se^2),
    n_changed_orig = n_changed, n_changed_rep = i.n_changed)]
  fwrite(cmp, file.path(O, "orig-vs-repaired.csv"))
}
# patch statistics (attempts, failures, refits) per variant and transition
st <- fread(file.path(O, "orig-stats.csv"))[, impl := "original"]
if (has_rep) st <- rbind(st, fread(file.path(R, "clumpy-stats.csv"))[variant %in% unique(oc$variant)][, impl := "repaired"], fill = TRUE)
pst <- st[, .(n_real = uniqueN(seed), quota = quota[1], allocated = mean(allocated), attempts = mean(attempts),
  failed = mean(failed), mean_patch = mean(mean_patch, na.rm = TRUE), refits = mean(refits), seconds = mean(seconds)),
  by = .(impl, variant, from, to)]
fwrite(tab, file.path(O, "table.csv")); fwrite(pst, file.path(O, "patch-stats.csv"))
fwrite(per_run, file.path(O, "per-run.csv"))
saveRDS(list(cdfs = cdfs, tab = tab), file.path(O, "cdfs.rds"))
options(width = 250)
print(tab[, .(variant, n_real, top5_true, top5_true_se, d_top5_true, d_top5_true_se, top5_pot, d_top5_pot, d_top5_pot_se,
  cdf_gap_true, cdf_gap_pot, n_changed, q12, q13, q21, q23, quota_short)], digits = 3)
if (!is.null(cmp)) print(cmp, digits = 3)
