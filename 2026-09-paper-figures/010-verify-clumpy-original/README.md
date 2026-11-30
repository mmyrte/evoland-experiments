# The original clumpy uPAM against the repaired one, on the Fig. 2 landscape

**Question.** The clumpy uPAM ensembles used to compare evoland.plus with clumpy came from a
*repaired* copy of clumpy, because `Unbiased.allocate()` does not run at the last clumpy commit.
Does that repaired copy behave like a clumpy that ran as committed?

**Answer.** Yes, within Monte Carlo error. The last 2022 clumpy commit that runs end to end
(`d398ffd`, 2022-09-24), run **unedited**, gives the same placement and quantity as the
repaired copy in all 10 variants compared. The largest difference is |z| = 1.9, in 20
comparisons; differences of up to about 2 standard errors are expected by chance. The
allocation loop, the Bayes adjustment, the P(Y) refit rule, the pivot test (GART) and the
patcher are the same code in both. The quantity drift (below) is in the original too.

![p_e curves](results/p_e-clumpy-orig-cmp.png)

## What was run

| part | version | source |
| --- | --- | --- |
| clumpy (original) | `d398ffd5…` "20220924 1321" (2022-09-24) | Mazy's history, grafted under [mmyrte/clumpy](https://github.com/mmyrte/clumpy) (`grafted/main`); also `gitlab.inria.fr/fmazy/clumpy` |
| ekde | `23827e0` "up bounds" (2022-11-28) | Mazy's ekde history, grafted the same way |
| hyperclip | `b538fa4` "fix side on borders" (2022-01-21, version 0.2.4) | Mazy's hyperclip history, grafted the same way |
| clumpy (repaired) | monorepo `fef9dd5` (`grafted/main`) + the REPAIR commit (branch `repaired-unbiased`) | mmyrte/clumpy |
| evoland.plus | `08bc07f` (uPAM avoid ON, uSAM), `1067810` (uPAM avoid OFF) | branch `upam-urn-update`, for context only |

Environment of the original: Python 3.8.20, numpy 1.22.3, scipy 1.8.0, pandas 1.4.2,
joblib 1.1.0, scikit-learn 1.1.1, Cython 0.29.37. These are the versions of Mazy's 2022
environment as far as ekde's committed pip log (`=0.0.8`) records them. The repaired copy ran
under the monorepo's environment (Python 3.13, numpy 1.26.4).

**Same inputs as the repaired comparison.** The landscape is that of Fig. 2 (90 × 90; L1 →
L2 calibration, allocation from L2). It has 4 transitions, 1→2, 1→3, 2→1 and 2→3, whose
rates, quotas and patch parameters are those evoland was given (`data/transitions.csv`). The
features are the two drivers plus the distance to each other changing class. Patches use
`GaussianPatcher` (rook) with sd = √area_var. Realisations 1–100 use threshold_update_P_Y =
0.01. Threshold 0 (clumpy's default) was run for 20 realisations, against 100 (60 for the
ranger potentials) for the repaired copy. There are two sets of potentials:

- **clumpy's own Bayes-eKDE potentials.** The potential metric uses each implementation's own
  first-pass P(v|u,z).
- **the ranger potentials of the Fig. 2 render.** P(Y|u,v) is set so that the first Bayes
  adjustment returns them.

### Which commit, and why `d398ffd`

[`scripts/probe.py`](scripts/probe.py) runs Calibrator.fit → Bayes (ekde KDE) →
Unbiased.allocate on the landscape for every first-parent commit from 2022-04-14 to the last
one (`ea1d471`, 2022-11-28). The constructor names are adapted per commit. No source is
edited. Results for all 83 commits are in
[`results/probe-commits.csv`](results/probe-commits.csv).

- **From 2022-10-21 to the last commit (10 commits), nothing runs.** The commits include
  `0497ce4`, which earlier notes called "the last working version". The cause is always a
  break inside clumpy, which a caller cannot work around:
  - `be2960c` imports a module it renamed (`_territory`).
  - `4fee80f` renames the Calibrator's attributes but not their uses.
  - From `0497ce4` on, `Calibrator.fit` calls `get_J(mask=)` on a LandUseLayer that takes
    `regions_layer=`.
  - From `be4c505` on, `Unbiased.allocate` has its half-refactored signature as well.
- **`d398ffd` (2022-09-24) is the latest commit that runs.** It runs with a pass-through
  feature selector supplied by the driver, and so does every earlier commit back to
  2022-05-20, with a few exceptions. The selector is needed for two reasons:
  - From `60fb329` (2022-08-24) on, the Calibrator's default `FeatureSelectors.fit_transform()`
    calls `fit()` without its required `bounds` argument.
  - ekde as committed (`23827e0`) reads bounds as one string per column. clumpy's own
    selectors return `(column, side)` tuples, which this ekde silently ignores, so the
    boundary correction of the distance features would be lost.
- **The last commit whose own default selector also runs is `fbd7710` (2022-08-23).** The
  allocation, TPE, patch, GART and layer code of `fbd7710`…`d398ffd` (and back to `e23090a`,
  2022-07-27) is identical. Only the calibrator's default selector differs. So the choice
  among these commits does not change the result.

**Why ekde `23827e0` and not the ekde of the same date.** The ekde commit before
`23827e0` is `18cddf0` (2022-02-02). It takes the reference point for the boundary hyperplanes
from the first sample (`X[0]`). On this landscape that point lies on the distance bound, so
`Unbiased.allocate` stops with hyperclip's "P should not belongs to the hyperplane" at every
commit. `23827e0` picks an interior point instead. The ekde released on PyPI as 0.0.8 on
2022-08-23, the day of `fbd7710`, already did this. Its source differs from `23827e0` only in
the bounds format (diffed, not run). So `23827e0` with per-column bounds is the closest
committed equivalent of the ekde the 2022 clumpy ran with.

### What the driver adds (`scripts/run_orig.py`)

Only these, no source edits:

1. **The pass-through feature selector** described above.
2. **ekde's per-predict `multiprocessing.Pool` replaced by an in-process starmap.** The results
   are identical. The pools are never joined, and with a P(Y) refit per pass they exhaust the
   memory.
3. **`UnbiasedMonoPixel` puts GART's 0 back to the initial class.** The 2022 code writes
   class 0 into every cell that does not transition. REPAIR M4 fixes the same defect in the
   repaired copy.
4. **Counters** around `Patcher.allocate` and `compute_P_Y`.

The real `Calibrator`, `Bayes`, `GaussianPatcher`, `TransitionMatrix`, `Unbiased` and
`UnbiasedMonoPixel` are used. The repaired comparison used a stand-in Calibrator instead.

## Behavioural differences, original (`d398ffd`) vs repaired (HEAD + REPAIR)

These were checked by AST comparison ([`scripts/astcmp.py`](scripts/astcmp.py)), which
ignores formatting and comments.

- **Identical:**
  - `Bayes.bayes_adjustment` and `Bayes.compute_P_Y`;
  - `Allocator._sample_pivot` and `_clean_proba`;
  - `Patcher.allocate`, `Patcher.sample`, `Patchers.area_mean` and `GaussianPatcher._sample`;
  - `Layer.get_neighbors_id` and `LandUseLayer.get_distance`.
- **`Unbiased.allocate` differs only in API names** (`get_X`/`get_Z`, `mask`/`regions_layer`,
  `transition_probabilities`/`compute`, `get_final_states`). The allocation loop, the
  `P_v`/area_mean division, the P(Y) refit rule (`n_used ≥ threshold × pool`, else subset
  P(Y)), `n_try = 1000` and the bookkeeping are the same code.
- **Quantity drift: present in the original.**
  - Each pass converts the remaining probability to a count with the current pool size
    (`P_v *= len(J)`), subtracts the patches, and converts back with the same size
    (`P_v /= len(J)`). Then the pool shrinks.
  - The next pass multiplies by the smaller pool, so the remaining count shrinks by
    len(J_new)/len(J_old) on every pass.
  - Both implementations fall short of the quota by the same amount: 5.2 % (avoid ON) and
    2.1 % (avoid OFF) at threshold 0.01 on clumpy's potentials, and 3.7–5.3 % at threshold 0.
- **GART re-seeding.** The original calls `np.random.seed(seed)` and then
  `np.random.seed(None)` around the draw, so it re-seeds numpy's global generator from OS
  entropy on every call. The original's realisations therefore cannot be replayed from a
  seed. The distribution is unchanged. REPAIR 6 removes only the re-seeding.
- **`UnbiasedMonoPixel`.** The 0-class defect described above, handled by the driver here and
  by REPAIR M4 there.
- **`create_proba_layer`** fills cells outside the pool with 0 (original) or NaN (HEAD). This
  has no effect: the patcher reads probabilities only for neighbours still in the initial pool.
- **Bayes fit interface.** The original takes labels V and keeps a dict of conditional
  estimators keyed by `np.unique(V)`. HEAD takes a one-hot W in `final_states` order, with a
  NullEstimator for empty columns. The order is the same here (2, 3 and 1, 3). The
  estimators are fitted on the same rows (verified).
- **eKDE numerics.**
  - The fitted bandwidths and the data are identical. The SVD whitening matrices are
    identical up to column signs, which differ between numpy 1.22 and 1.26 (verified for
    P(Y) and P(Y|u,v)).
  - The signs shift the binning grid, so the first-pass potentials of the two
    implementations correlate at 0.997–0.9995. The largest cell-wise difference is 0.34, for
    2→3.
  - The monorepo's Cython edits to ekde (`/` → `//` on ints) are equivalent under Cython
    0.29's language_level 2.

## Results (`results/table.csv`, `results/orig-vs-repaired.csv`)

Columns:

- **top-5 %**: mean share of a realisation's changed cells whose probability ranks in the
  top 5 % of the candidate cells of that transition, ± SE over realisations. "true" ranks by
  the true probability, "pot" by the potentials the allocator was given.
- **Δ**: the same share minus that of the implementation's own mono-pixel run on the same
  potentials.
- **CDF gap**: the largest gap between the median p_e curve and that of the own mono-pixel run.
- **quantity**: mean cells allocated per transition. The quotas are 294 / 32 / 56 / 191.

| variant | n orig / rep | top-5 % true, orig | top-5 % true, rep | Δ true, orig | Δ true, rep | Δ pot, orig | Δ pot, rep | CDF gap pot, orig / rep | quantity orig (1→2/1→3/2→1/2→3) | quantity rep |
| --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- |
| mono, clumpy pot | 100/100 | 0.169 ± 0.001 | 0.167 ± 0.001 | — | — | — | — | — | 294/31.6/56.1/192 | 294/31.9/57.0/190 |
| mono, ranger pot | 100/100 | 0.341 ± 0.002 | 0.341 ± 0.002 | — | — | — | — | — | 293/32.3/55.3/191 | 295/32.0/55.7/189 |
| uPAM avoid ON, clumpy pot, thr 0.01 | 100/100 | 0.157 ± 0.001 | 0.155 ± 0.001 | −0.012 ± 0.002 | −0.012 ± 0.001 | −0.158 ± 0.002 | −0.157 ± 0.002 | 0.164 / 0.156 | 278/31.9/53.4/180 | 278/31.9/53.5/181 |
| uPAM avoid ON, ranger pot, thr 0.01 | 100/100 | 0.267 ± 0.002 | 0.268 ± 0.001 | −0.074 ± 0.002 | −0.073 ± 0.002 | −0.082 ± 0.002 | −0.080 ± 0.002 | 0.097 / 0.097 | 282/32.1/53.9/183 | 283/32.0/53.9/183 |
| uPAM avoid OFF, clumpy pot, thr 0.01 | 100/100 | 0.143 ± 0.001 | 0.141 ± 0.001 | −0.025 ± 0.002 | −0.026 ± 0.002 | −0.041 ± 0.002 | −0.041 ± 0.002 | 0.042 / 0.047 | 288/31.9/53.7/187 | 288/32.0/54.1/187 |
| uPAM avoid OFF, ranger pot, thr 0.01 | 100/100 | 0.292 ± 0.002 | 0.291 ± 0.002 | −0.049 ± 0.002 | −0.049 ± 0.003 | −0.045 ± 0.003 | −0.044 ± 0.003 | 0.049 / 0.047 | 287/32.1/54.0/186 | 288/32.5/53.7/186 |
| uPAM avoid ON, clumpy pot, thr 0 | 20/100 | 0.154 ± 0.003 | 0.158 ± 0.001 | −0.014 ± 0.003 | −0.009 ± 0.001 | −0.161 ± 0.003 | −0.160 ± 0.002 | 0.167 / 0.159 | 278/31.5/53.1/181 | 278/31.4/53.1/181 |
| uPAM avoid ON, ranger pot, thr 0 | 20/60 | 0.270 ± 0.004 | 0.268 ± 0.002 | −0.070 ± 0.005 | −0.072 ± 0.002 | −0.077 ± 0.005 | −0.077 ± 0.003 | 0.088 / 0.093 | 281/31.2/53.5/182 | 281/31.5/53.5/182 |
| uPAM avoid OFF, clumpy pot, thr 0 | 20/100 | 0.144 ± 0.003 | 0.144 ± 0.001 | −0.025 ± 0.003 | −0.023 ± 0.002 | −0.046 ± 0.004 | −0.038 ± 0.002 | 0.046 / 0.044 | 282/31.3/53.9/184 | 282/31.4/53.8/184 |
| uPAM avoid OFF, ranger pot, thr 0 | 20/60 | 0.297 ± 0.004 | 0.289 ± 0.002 | −0.043 ± 0.004 | −0.052 ± 0.003 | −0.042 ± 0.005 | −0.043 ± 0.003 | 0.049 / 0.046 | 282/31.4/54.0/184 | 282/31.4/53.9/184 |

The patch statistics agree as well (`results/patch-stats.csv`). These are attempts, failed
patches, mean patch size (5.6–5.8 cells per successful pivot) and P(Y) refits. Refits are
about 15 per anterior class at threshold 0.01. At threshold 0 every class runs into the
1000-pass cap. For reference, evoland.plus 08bc07f (avoid ON) gives Δ true −0.026 on the
ranger potentials and Δ pot −0.152 on clumpy's potentials. 1067810 (avoid OFF) gives −0.005
and −0.010, with the quota met exactly.

## How to rerun

```bash
# 0. the grafted clumpy history (holds the original clumpy, ekde and hyperclip commits)
git clone https://github.com/mmyrte/clumpy && git -C clumpy fetch origin grafted/main
export CLUMPY_GIT=$PWD/clumpy WORK=$PWD/clumpy-orig-work \
       CMP_DATA=$PWD/2026-09-paper-figures/010-verify-clumpy-original/data
cd 2026-09-paper-figures/010-verify-clumpy-original
# 1. sources of d398ffd / 23827e0 / b538fa4, Python 3.8 venv (uv), cython extensions
scripts/setup.sh && . $WORK/env.sh
# 2. (optional) which commits run
for c in $(git -C $CLUMPY_GIT rev-list --first-parent --abbrev-commit ea1d471 --since=2022-04-14); do scripts/probe-commit.sh $c; done
# 3. ensembles: 4 processes each; about 2 s per realisation at threshold 0.01, 120 s at 0
export DATA=$CMP_DATA OUT=$WORK/out; mkdir -p $OUT
HERE=$PWD; (cd $OUT && PYTHONPATH=$CLUMPY_SRC:$EKDE_SRC:$HYPERCLIP_SRC $PY $HERE/scripts/run_orig.py potentials $DATA $OUT)
for v in mono mono-rangerpot upam-{avoid,merge}-t0.01{,-rangerpot}; do scripts/launch.sh $v 4 100; done
for v in upam-{avoid,merge}-t0{,-rangerpot}; do scripts/launch.sh $v 4 20; done
python scripts/collect.py $DATA $OUT
# 4. tables and plot (data.table, ggplot2, patchwork). CMP_REPAIRED: the repaired side, see below
CMP_ORIG=$OUT CMP_REPAIRED=<repaired out> Rscript scripts/analyse.r
CMP_ORIG=$OUT Rscript scripts/plot.r
```

**The repaired side** (`CMP_REPAIRED`) comes from the earlier comparison:

- `scripts/run_repaired.py`, run with the clumpy package of branch `repaired-unbiased` on
  `PYTHONPATH`. `fit OUT` first, then `allocate OUT VARIANT SEED0 N` per working directory
  holding `tpe.pkl`.
- `collect.py $DATA <dir> clumpy` gives `clumpy-changes.csv` and `clumpy-stats.csv`. The
  potentials are `clumpy-potentials.csv`, written by `fit`.
- `scripts/run_evoland.r` produces `evo_<tag>.rds` from an evoland.plus library.

`analyse.r` runs without `CMP_REPAIRED` (original only). The per-realisation maps, the
`.npy`/`.rds` files and the environments are not committed.
