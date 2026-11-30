"""Run the ORIGINAL clumpy (2022 commit, unedited) on the Fig. 2 landscape.

Usage (clumpy, ekde and hyperclip of the commits named in the README on PYTHONPATH):
  python run_orig.py potentials DATA_DIR OUT_DIR              # first-pass P(v|u,z) of the fitted TPE
  python run_orig.py allocate   DATA_DIR OUT_DIR VARIANT SEED0 N

VARIANT is one of
  mono                     UnbiasedMonoPixel (uSAM)
  upam-avoid-t<thr>        Unbiased + GaussianPatcher, avoid_aggregation=True, threshold_update_P_Y=thr
  upam-merge-t<thr>        the same with avoid_aggregation=False
each optionally suffixed with -rangerpot (the ranger potentials of the Fig. 2 render instead of
clumpy's eKDE P(Y|u,v)).

Everything is clumpy's own code as committed: Calibrator (fit), Bayes TPE with an ekde KDE,
GaussianPatcher/Patchers, Unbiased, UnbiasedMonoPixel, TransitionMatrix, LandUseLayer,
FeatureLayer. The driver supplies only
  * a pass-through feature selector (no feature selection, as in the repaired comparison).
    The committed FeatureSelectors.fit_transform() calls fit() without its `bounds` argument
    (TypeError from 60fb329 on), and ekde 23827e0 expects bounds as one string per column,
    which is what this selector's get_bounds() returns (clumpy's own rule: distances 'left').
  * ekde's per-predict multiprocessing Pool replaced by an in-process starmap (identical
    results; the leaked worker processes exhausted the memory otherwise).
  * for UnbiasedMonoPixel: the committed allocate() writes GART's 0 ("no transition drawn")
    into every non-transitioning cell; the driver puts those cells back to the initial class.
  * counters around Patcher.allocate and Bayes.compute_P_Y (attempts, failures, refits).
Note: clumpy's GART re-seeds numpy's global generator from OS entropy on every call
(np.random.seed(None)), so the seeds below fix only the first draws of a realisation; the
original's realisations are not replayable. This does not change their distribution.
"""

import copy
import os
import sys
import time
import warnings

import numpy as np
import pandas as pd

warnings.filterwarnings("ignore")

import clumpy  # noqa: E402
from clumpy import LandUseLayer, FeatureLayer, TransitionMatrix, Palette, State  # noqa: E402
from clumpy.calibration import Calibrator  # noqa: E402
from clumpy.transition_probability_estimation import Bayes  # noqa: E402
from clumpy.patch import GaussianPatcher, Patchers  # noqa: E402
from clumpy.allocation import Unbiased, UnbiasedMonoPixel  # noqa: E402
import ekde.base  # noqa: E402
from ekde import KDE  # noqa: E402


class SerialPool:
    def __init__(self, processes=None):
        pass

    def starmap(self, f, it):
        return [f(*[np.array(a) if isinstance(a, np.ndarray) else a for a in args]) for args in it]

    def close(self):
        pass


ekde.base.Pool = SerialPool

SHAPE = (90, 90)
FIT_SEED = 20261130


class PassThrough:
    """No feature selection; bounds as ekde 23827e0 reads them (one entry per column)."""

    def fit_transform(self, X, V=None):
        return X

    def transform(self, X):
        return X

    def get_bounds(self, features):
        return ["left" if isinstance(f, int) else f.bounded for f in features]


def load(D):
    land = pd.read_csv(os.path.join(D, "landscape.csv")).sort_values("cell")
    tr = pd.read_csv(os.path.join(D, "transitions.csv"))
    L1 = LandUseLayer(land["lulc1"].to_numpy().reshape(SHAPE))
    L2 = LandUseLayer(land["lulc2"].to_numpy().reshape(SHAPE))
    acc = FeatureLayer(land["acc"].to_numpy().reshape(SHAPE), label="accessibility")
    sq = FeatureLayer(land["sq"].to_numpy().reshape(SHAPE), label="site_quality")
    states = {i: State(label=str(i), value=i, color="#000000") for i in (1, 2, 3)}
    pal = Palette(list(states.values()))
    M = np.zeros((3, 3))
    for _, r in tr.iterrows():
        M[int(r["from"]) - 1, int(r["to"]) - 1] = r["rate"]
    for i in range(3):
        M[i, i] = 1 - M[i].sum()
    tm = TransitionMatrix(M, pal, pal)
    return land, tr, L1, L2, acc, sq, states, tm


def features_for(u, acc, sq):
    return [acc, sq] + [v for v in (1, 2, 3) if v != u]


def make_patchers(tr, u, avoid, log):
    patchers = Patchers()
    for _, r in tr[tr["from"] == u].iterrows():
        p = GaussianPatcher(
            initial_state=int(u), final_state=int(r["to"]),
            area_mean=float(r["area_mean"]),
            area_cov=float(np.sqrt(r["area_var"])),  # GaussianPatcher's area_cov is the sd
            eccentricity=float(r["elongation"]),
            neighbors_structure="rook",
            avoid_aggregation=avoid,
        )
        orig = p.allocate
        key = (int(u), int(r["to"]))

        def counted(lul, lul_origin, j, proba_layer, _orig=orig, _key=key):
            s, J_used = _orig(lul=lul, lul_origin=lul_origin, j=j, proba_layer=proba_layer)
            log.append((_key[0], _key[1], int(s), len(J_used)))
            return s, J_used

        p.allocate = counted
        patchers[int(r["to"])] = p
    return patchers


def fitted_calibrators(L1, L2, tr, acc, sq, states):
    cals = {}
    for u in sorted(tr["from"].unique()):
        u = int(u)
        np.random.seed(FIT_SEED + u)
        cal = Calibrator(initial_state=states[u], final_states=[int(v) for v in tr.loc[tr["from"] == u, "to"]],
                         tpe=Bayes(initial_state=u, density_estimator=KDE()),
                         feature_selector=PassThrough(), patchers=None)
        cal.fit(lul_initial=L1, lul_final=L2, features=features_for(u, acc, sq))
        cals[u] = cal
    return cals


def potentials(D, out_dir):
    land, tr, L1, L2, acc, sq, states, tm = load(D)
    cals = fitted_calibrators(L1, L2, tr, acc, sq, states)
    rows = []
    for u, cal in cals.items():
        J2 = L2.get_J(state=u)
        Y = L2.get_X(J=J2, features=cal.features)
        P_v = np.array([tm.get(u, int(v)) for v in cal.tpe.get_final_states()])
        np.random.seed(FIT_SEED + 10 + u)
        P, fs = copy.deepcopy(cal.tpe).transition_probabilities(J=J2, Y=Y, P_v=P_v)
        for k, v in enumerate(fs):
            rows.append(pd.DataFrame({"from": u, "to": int(v), "cell": J2 + 1, "p": P[:, k]}))
        print(f"class {u}: final states {list(map(int, fs))}, pool n={len(J2)}, P col means {P.mean(axis=0)}")
    pd.concat(rows).to_csv(os.path.join(out_dir, "clumpy-potentials-orig.csv"), index=False)


def allocate(D, out_dir, variant, seed0, n):
    land, tr, L1, L2, acc, sq, states, tm = load(D)
    cals0 = fitted_calibrators(L1, L2, tr, acc, sq, states)
    rangerpot = variant.endswith("-rangerpot")
    base = variant[: -len("-rangerpot")] if rangerpot else variant
    if rangerpot:
        rp = pd.read_csv(os.path.join(D, "ranger-potentials.csv")).merge(tr[["id_trans", "from", "to"]], on="id_trans")
    mono = base == "mono"
    if not mono:
        parts = base.split("-")
        avoid = parts[1] == "avoid"
        thr = float(parts[2][1:])
    posts, stats = [], []
    for seed in range(seed0, seed0 + n):
        np.random.seed(seed)
        lul = L2.copy()
        lul_origin = L2.copy()
        t0 = time.time()
        log, n_refit = [], {}
        for u in sorted(tr["from"].unique()):
            u = int(u)
            cal = copy.deepcopy(cals0[u])
            if rangerpot:
                # as in the repaired comparison: P(Y|u,v) := p_ranger(v|z) P(Y|u) / P(v|u) on the
                # initial pool, so that the first Bayes adjustment returns the ranger potentials
                J0 = lul_origin.get_J(state=u)
                Y0 = lul_origin.get_X(J=J0, features=cal.features)
                PY0 = copy.deepcopy(cal.tpe).compute_P_Y(Y0)[:, 0]
                cols = []
                for v in cal.tpe.get_final_states():
                    dense = np.zeros(lul_origin.size)
                    g = rp[(rp["from"] == u) & (rp["to"] == int(v))]
                    dense[g["cell"].to_numpy() - 1] = g["value"].to_numpy()
                    cols.append(dense[J0] * PY0 / tm.get(u, int(v)))
                PYv = np.column_stack(cols)
                cal.tpe.compute_P_Y__v = lambda J, Y, _m=PYv: _m.copy()
            if mono:
                lul, _ = UnbiasedMonoPixel(calibrator=cal).allocate(lul=lul, tm=tm, lul_origin=lul_origin)
                stay = (np.asarray(lul_origin) == u) & (np.asarray(lul) == 0)
                lul[stay] = u
            else:
                cal.patchers = make_patchers(tr, u, avoid, log)
                cnt = {"n": 0}
                orig_cpy = cal.tpe.compute_P_Y

                def cpy(Y, _o=orig_cpy, _c=cnt):
                    _c["n"] += 1
                    return _o(Y)

                cal.tpe.compute_P_Y = cpy
                lul, _ = Unbiased(calibrator=cal, threshold_update_P_Y=thr, n_try=10**3).allocate(
                    lul=lul, tm=tm, lul_origin=lul_origin)
                n_refit[u] = cnt["n"]
        secs = time.time() - t0
        post = np.asarray(lul).ravel().astype(np.int8)
        assert np.all(post > 0), "class 0 left in the allocated map"
        posts.append(post)
        lg = pd.DataFrame(log, columns=["from", "to", "s", "n_used"])
        for _, r in tr.iterrows():
            u, v = int(r["from"]), int(r["to"])
            a = lg[(lg["from"] == u) & (lg["to"] == v)]
            stats.append({
                "variant": variant, "seed": seed, "from": u, "to": v, "quota": int(r["quota"]),
                "allocated": int(np.sum((L2.ravel() == u) & (post == v))),
                "attempts": len(a), "failed": int((a["s"] == 0).sum()),
                "mean_patch": float(a.loc[a["s"] > 0, "s"].mean()) if (a["s"] > 0).any() else np.nan,
                "refits": n_refit.get(u, 0), "seconds": secs,
            })
        print(f"{variant} seed {seed}: {secs:.1f} s, refits {n_refit}", flush=True)
    tag = f"{variant}_{seed0}_{n}"
    np.save(os.path.join(out_dir, f"post_{tag}.npy"), np.stack(posts))
    pd.DataFrame(stats).to_csv(os.path.join(out_dir, f"stats_{tag}.csv"), index=False)


if __name__ == "__main__":
    cmd = sys.argv[1]
    if cmd == "potentials":
        potentials(sys.argv[2], sys.argv[3])
    elif cmd == "allocate":
        allocate(sys.argv[2], sys.argv[3], sys.argv[4], int(sys.argv[5]), int(sys.argv[6]))
