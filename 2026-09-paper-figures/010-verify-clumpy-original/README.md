# CLUMPY as published in 2022 against the repaired copy

The comparisons of `evoland.plus` with CLUMPY's uPAM use a *repaired* copy of CLUMPY, because `Unbiased.allocate()` does not run at its last commit.
This check asks whether that copy behaves like a CLUMPY that ran as committed.

**It does.**
The last commit that runs end to end (`d398ffd`, 2022-09-24), without edits, gives the same placement and quantity as the repaired copy in all ten variants, within Monte Carlo error ([`results/orig-vs-repaired.csv`](results/orig-vs-repaired.csv)).
Both displace change when patches must not touch, more than `evoland.plus` does, and both fall a few percent short of the quota, because each pass rescales the remaining demand by a pool that has shrunk.

![Placement of change in the original and the repaired CLUMPY](results/p_e-clumpy-orig-cmp.png)

## Set-up

The landscape, transitions, patch parameters and random-forest potentials in `data/` are those of an earlier Fig. 2, whose synthetic process had forest instead of arable land on the better sites.
Each variant runs on two sets of potentials, those and CLUMPY's own kernel density estimates.

| Part | Commit in [mmyrte/clumpy](https://github.com/mmyrte/clumpy) |
| --- | --- |
| clumpy, original | `d398ffd` |
| ekde | `23827e0`; its predecessor fails on this landscape, and the release of that time matches this commit |
| hyperclip | `b538fa4` |
| clumpy, repaired | `649ea8a`, branch `repaired-unbiased` |

`d398ffd` was found by running every commit of 2022 ([`scripts/probe.py`](scripts/probe.py), [`results/probe-commits.csv`](results/probe-commits.csv)); every later one breaks inside clumpy.
The driver `scripts/run_orig.py` adds a pass-through feature selector and replaces a process pool that exhausts the memory; the allocation code is untouched.
The two versions share the allocation loop, the Bayes adjustment, the pivot test and the patcher ([`scripts/astcmp.py`](scripts/astcmp.py)).
The original reseeds from the operating system on every draw, so its realizations cannot be replayed.

## Rerunning

This check is not part of the numbered pipeline: it needs its own Python 3.8 environment.

```bash
git clone https://github.com/mmyrte/clumpy
export CLUMPY_GIT=$PWD/clumpy WORK=$PWD/clumpy-orig-work \
  CMP_DATA=$PWD/2026-09-paper-figures/010-verify-clumpy-original/data
cd 2026-09-paper-figures/010-verify-clumpy-original
scripts/setup.sh && . $WORK/env.sh
export DATA=$CMP_DATA OUT=$WORK/out HERE=$PWD; mkdir -p $OUT
(cd $OUT && PYTHONPATH=$CLUMPY_SRC:$EKDE_SRC:$HYPERCLIP_SRC $PY $HERE/scripts/run_orig.py potentials $DATA $OUT)
for v in mono mono-rangerpot upam-{avoid,merge}-t0.01{,-rangerpot}; do scripts/launch.sh $v 4 100; done
for v in upam-{avoid,merge}-t0{,-rangerpot}; do scripts/launch.sh $v 4 20; done
python scripts/collect.py $DATA $OUT
CMP_ORIG=$OUT Rscript scripts/analyse.r
CMP_ORIG=$OUT Rscript scripts/plot.r
```

`analyse.r` compares with the repaired copy when `CMP_REPAIRED` names a directory with its ensembles, made by `scripts/run_repaired.py` and `scripts/collect.py`; `scripts/run_evoland.r` makes those of `evoland.plus`.
