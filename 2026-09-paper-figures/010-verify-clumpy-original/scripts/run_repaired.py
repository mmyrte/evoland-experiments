"""Run the (repaired) reference clumpy on the Fig. 2 landscape.

Usage:
  python run_clumpy.py fit      OUT_DIR                 # fit the Bayes-eKDE TPE once, export P(v|u,z)
  python run_clumpy.py allocate OUT_DIR VARIANT SEED0 N  # N realisations, seeds SEED0..SEED0+N-1

VARIANT is one of
  upam-avoid-t<thr>          Unbiased + GaussianPatcher, avoid_aggregation=True, threshold_update_P_Y=thr
  upam-merge-t<thr>          the same with avoid_aggregation=False
  upam-avoid-t<thr>-evoarea  as upam-avoid, patch areas drawn as evoland draws them (log-normal,
                             rounded) instead of GaussianPatcher's normal (grown to ceiling)
  upam-merge-t<thr>-evoarea
  mono                       UnbiasedMonoPixel (uSAM)

The clumpy code is the monorepo package with the REPAIR commit (branch repaired-unbiased; PYTHONPATH); the allocators are called as
they are, through a stand-in for the Calibrator (whose own code no longer runs at HEAD): it
carries initial_state, final_states, features, an identity feature_selector, the fitted Bayes
TPE and the Patchers, the attributes Unbiased.allocate() reads.  The driver only wraps each
Patcher.allocate() to count attempts, failures and patch sizes; it changes nothing they do.
"""

import copy
import os
import pickle
import sys
import time
import types
import warnings

import numpy as np
import pandas as pd

warnings.filterwarnings("ignore")

import clumpy  # noqa: E402
from clumpy.layer import LandUseLayer  # noqa: E402
from clumpy.layer._ev_layer import EVLayer, get_bounds  # noqa: E402
from clumpy.patch import GaussianPatcher, Patchers  # noqa: E402
from clumpy.transition_probability_estimation._bayes import Bayes  # noqa: E402
from clumpy.allocation._unbiased import Unbiased  # noqa: E402
from clumpy.allocation._unbiased_mono_pixel import UnbiasedMonoPixel  # noqa: E402

import itertools  # noqa: E402
import ekde.base  # noqa: E402


class SerialPool:
    """ekde's KDE.predict() opens a multiprocessing Pool on every call (n_jobs=1 here) and closes
    it without joining; with a P(Y) refit per pass the leaked workers filled the memory (OOM).
    The same starmap is run in-process: identical results, no worker processes."""

    def __init__(self, processes=None):
        pass

    def starmap(self, f, it):
        # a worker received its arguments pickled, i.e. as writable copies of the memmaps
        return [f(*[np.array(a) if isinstance(a, np.ndarray) else a for a in args]) for args in it]

    def close(self):
        pass


ekde.base.Pool = SerialPool

HERE = os.path.dirname(os.path.abspath(__file__))
DATA = os.environ.get("CMP_DATA", os.path.join(HERE, "..", "data"))
SHAPE = (90, 90)
FIT_SEED = 20261130


class State(int):
    """An int with .value, as clumpy's State (Allocator._clean_proba reads .value)."""

    @property
    def value(self):
        return int(self)


class Identity:
    def transform(self, X):
        return X


class TM:
    """Stand-in for TransitionMatrix.get(u, v): the demanded rate of each transition."""

    def __init__(self, tr):
        self.r = {(int(a), int(b)): float(c) for a, b, c in zip(tr["from"], tr["to"], tr["rate"])}

    def get(self, u, v):
        return self.r.get((u, v), 0.0)


def load():
    land = pd.read_csv(os.path.join(DATA, "landscape.csv")).sort_values("cell")
    tr = pd.read_csv(os.path.join(DATA, "transitions.csv"))
    L1 = LandUseLayer(land["lulc1"].to_numpy().reshape(SHAPE))
    L2 = LandUseLayer(land["lulc2"].to_numpy().reshape(SHAPE))
    acc = EVLayer(land["acc"].to_numpy().reshape(SHAPE), label="accessibility")
    sq = EVLayer(land["sq"].to_numpy().reshape(SHAPE), label="site_quality")
    return land, tr, L1, L2, acc, sq


def features_for(u, acc, sq):
    # the two drivers and the distance to each other changing class (clumpy's distance features,
    # computed by LandUseLayer.get_distance on the map the cells are read from)
    return [acc, sq] + [v for v in (1, 2, 3) if v != u]


def fit(out_dir):
    land, tr, L1, L2, acc, sq = load()
    tpes = {}
    rows = []
    for u in sorted(tr["from"].unique()):
        final_states = [int(v) for v in tr.loc[tr["from"] == u, "to"]]
        evs = features_for(u, acc, sq)
        J = L1.get_J(state=u)  # ascending cell order (row order fixes the eKDE whitening signs)
        Z = L1.get_Z(J=J, evs=evs)
        V = np.asarray(L2.flat[J])
        W = np.stack([V == v for v in final_states], axis=1)
        np.random.seed(FIT_SEED + u)
        tpe = Bayes(density_estimator="ekde", n_corrections_max=1000, n_fit_max=10**5)
        tpe.fit(Z=Z, W=W, bounds=get_bounds(evs))
        tpes[int(u)] = tpe
        # first-pass P(v|u,z) on the allocation pool, with P(v|u) the demanded rate, as
        # UnbiasedMonoPixel computes it (and Unbiased before dividing P(v|u) by E(sigma))
        J2 = L2.get_J(state=u)
        Y = L2.get_Z(J=J2, evs=evs)
        P_v = np.array([TM(tr).get(int(u), v) for v in final_states])
        np.random.seed(FIT_SEED + 10 + u)
        P = copy.deepcopy(tpe).compute(Y=Y, P_v=P_v)
        for k, v in enumerate(final_states):
            rows.append(pd.DataFrame({"from": u, "to": v, "cell": J2 + 1, "p": P[:, k]}))
        print(f"class {u}: calibration n={len(J)} per final state {W.sum(axis=0)}, "
              f"pool n={len(J2)}, P col means {P.mean(axis=0)}, max {P.max(axis=0)}")
    with open(os.path.join(out_dir, "tpe.pkl"), "wb") as f:
        pickle.dump(tpes, f)
    pd.concat(rows).to_csv(os.path.join(out_dir, "clumpy-potentials.csv"), index=False)


def evoland_area_sample(self, n):
    """Patch areas as evoland draws them (log-normal with the given mean and variance, rounded
    to whole cells, at least 1); clumpy then grows exactly that many cells."""
    e, v = self.area_mean, self.area_cov ** 2
    if v <= 0:
        a = np.full(n, max(1.0, float(np.round(e))))
    else:
        meanlog = np.log(e * e / np.sqrt(v + e * e))
        sdlog = np.sqrt(np.log(v / (e * e) + 1.0))
        a = np.maximum(1.0, np.floor(np.random.lognormal(meanlog, sdlog, size=n) + 0.5))
    return a, np.ones(n) * self.eccentricity


def make_patchers(tr, u, avoid, evoarea, log):
    patchers = Patchers()
    for _, r in tr[tr["from"] == u].iterrows():
        p = GaussianPatcher(
            area_mean=float(r["area_mean"]),
            area_cov=float(np.sqrt(r["area_var"])),  # GaussianPatcher's area_cov is the sd
            eccentricity=float(r["elongation"]),
            neighbors_structure="rook",
            avoid_aggregation=avoid,
        )
        p.initial_state = int(u)
        p.final_state = int(r["to"])
        if evoarea:
            p._sample = types.MethodType(evoland_area_sample, p)
        orig = p.allocate
        key = (int(u), int(r["to"]))

        def counted(lul, lul_origin, j, proba_layer, _orig=orig, _key=key):
            s, J_used = _orig(lul=lul, lul_origin=lul_origin, j=j, proba_layer=proba_layer)
            log.append((_key[0], _key[1], int(s), len(J_used)))
            return s, J_used

        p.allocate = counted
        patchers[int(r["to"])] = p
    return patchers


class Shim:
    pass


def allocate(out_dir, variant, seed0, n):
    land, tr, L1, L2, acc, sq = load()
    with open(os.path.join(out_dir, "tpe.pkl"), "rb") as f:
        tpes = pickle.load(f)
    rangerpot = variant.endswith("-rangerpot")
    base = variant[: -len("-rangerpot")] if rangerpot else variant
    if rangerpot:
        rp = pd.read_csv(os.path.join(DATA, "ranger-potentials.csv")).merge(tr[["id_trans", "from", "to"]], on="id_trans")
    mono = base == "mono"
    if not mono:
        parts = base.split("-")
        avoid = parts[1] == "avoid"
        thr = float(parts[2][1:])
        evoarea = base.endswith("-evoarea")
    tm = TM(tr)
    posts, stats = [], []
    for seed in range(seed0, seed0 + n):
        np.random.seed(seed)
        lul = L2.copy()
        lul_origin = L2.copy()
        t0 = time.time()
        log = []
        n_refit = {}
        for u in sorted(tr["from"].unique()):
            cal = Shim()
            cal.initial_state = State(int(u))
            cal.final_states = [int(v) for v in tr.loc[tr["from"] == u, "to"]]
            cal.features = features_for(int(u), acc, sq)
            cal.feature_selector = Identity()
            cal.tpe = copy.deepcopy(tpes[int(u)])
            if rangerpot:
                # clumpy's allocators and update on the ranger potentials of the Fig. 2 render:
                # P(Y|u) is clumpy's eKDE on the pool (refitted by Unbiased as usual), and
                # P(Y|u,v) is set to p_ranger(v|z) P(Y|u) / P(v|u) on the initial pool, so that
                # the Bayes adjustment returns the ranger potentials on the first pass.
                J0 = lul_origin.get_J(state=int(u))
                Y0 = lul_origin.get_Z(J=J0, evs=cal.features)
                PY0 = copy.deepcopy(cal.tpe).compute_P_Y(Y0)[:, 0]
                cols = []
                for v in cal.final_states:
                    dense = np.zeros(lul_origin.size)
                    g = rp[(rp["from"] == u) & (rp["to"] == v)]
                    dense[g["cell"].to_numpy() - 1] = g["value"].to_numpy()
                    cols.append(dense[J0] * PY0 / tm.get(int(u), v))
                PYv = np.column_stack(cols)
                cal.tpe.compute_P_Y__v = lambda Y, _m=PYv: _m.copy()
            if mono:
                alloc = UnbiasedMonoPixel(calibrator=cal)
                lul, _ = alloc.allocate(lul=lul, tm=tm, lul_origin=lul_origin)
            else:
                cal.patchers = make_patchers(tr, int(u), avoid, evoarea, log)
                # count P(Y) refits: compute_P_Y is called whenever P_Y is None
                cnt = {"n": 0}
                orig_cpy = cal.tpe.compute_P_Y

                def cpy(Y, _o=orig_cpy, _c=cnt):
                    _c["n"] += 1
                    return _o(Y)

                cal.tpe.compute_P_Y = cpy
                alloc = Unbiased(calibrator=cal, threshold_update_P_Y=thr, n_try=10**3)
                lul, _ = alloc.allocate(luc_layer=lul, tm=tm, luc_layer_origin=lul_origin)
                n_refit[int(u)] = cnt["n"]
        secs = time.time() - t0
        post = np.asarray(lul).ravel().astype(np.int8)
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
    if cmd == "fit":
        fit(sys.argv[2])
    elif cmd == "allocate":
        allocate(sys.argv[2], sys.argv[3], int(sys.argv[4]), int(sys.argv[5]))
