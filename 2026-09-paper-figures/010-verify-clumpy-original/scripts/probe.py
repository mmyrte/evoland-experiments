"""Probe whether a 2022 clumpy commit runs Calibrator.fit + Unbiased.allocate end to end
(no source edits). usage: probe.py DATA_DIR [thr]"""
import sys, os, time, traceback, warnings
warnings.filterwarnings("ignore")
import numpy as np, pandas as pd
import clumpy, inspect
def mk(cls, **kw):
    ps = inspect.signature(cls.__init__).parameters
    o = cls(**{k: v for k, v in kw.items() if k in ps})
    for k, v in kw.items():
        if k not in ps: setattr(o, k, v)
    return o
from clumpy import LandUseLayer
from clumpy.calibration import Calibrator
from clumpy.transition_probability_estimation import Bayes
from clumpy.patch import GaussianPatcher, Patchers
from clumpy.allocation import Unbiased
from ekde import KDE
try:
    from clumpy import FeatureLayer as EV
except ImportError:
    from clumpy import EVLayer as EV
class PassThrough:
    """No feature selection; bounds in the per-column format of ekde 23827e0."""
    def fit_transform(self, X, V=None): return X
    def transform(self, X): return X
    def get_bounds(self, features):
        return [getattr(f, "bounded", "none") if not isinstance(f, int) else "left" for f in features]
SEL = os.environ.get("PROBE_SELECTOR", "pass") == "pass"
D = sys.argv[1]; thr = float(sys.argv[2]) if len(sys.argv) > 2 else 0.01
land = pd.read_csv(os.path.join(D, "landscape.csv")).sort_values("cell")
tr = pd.read_csv(os.path.join(D, "transitions.csv"))
S = (90, 90)
L1 = LandUseLayer(land.lulc1.to_numpy().reshape(S)); L2 = LandUseLayer(land.lulc2.to_numpy().reshape(S))
acc = EV(land.acc.to_numpy().reshape(S), label="acc"); sq = EV(land.sq.to_numpy().reshape(S), label="sq")
from clumpy import TransitionMatrix, Palette, State
states = [State(value=i, label=str(i), color="#000000") for i in (1, 2, 3)]
pal = Palette(states)
M = np.zeros((3, 3))
for _, r in tr.iterrows(): M[int(r["from"]) - 1, int(r["to"]) - 1] = r["rate"]
for i in range(3): M[i, i] = 1 - M[i].sum()
tm = TransitionMatrix(M, pal, pal)
np.random.seed(1)
lul = L2.copy(); origin = L2.copy()
for u in (1, 2):
    fs = [int(v) for v in tr.loc[tr["from"] == u, "to"]]
    feats = [acc, sq] + [v for v in (1, 2, 3) if v != u]
    pp = Patchers()
    for _, r in tr[tr["from"] == u].iterrows():
        pp[int(r["to"])] = mk(GaussianPatcher, initial_state=u, final_state=int(r["to"]), area_mean=float(r.area_mean),
                                           area_cov=float(np.sqrt(r.area_var)), eccentricity=float(r.elongation))
    tpe = mk(Bayes, initial_state=u, density_estimator=KDE())
    cps = inspect.signature(Calibrator.__init__).parameters
    kw = dict(initial_state=states[u - 1], final_states=list(fs), patchers=pp)
    kw["tpe" if "tpe" in cps else "transition_probability_estimator"] = tpe
    if SEL: kw["feature_selector" if "feature_selector" in cps else "ev_selector"] = PassThrough()
    cal = Calibrator(**kw)
    t0 = time.time()
    cal.fit(lul_initial=L1, lul_final=L2, features=feats)
    t1 = time.time()
    lul, pl = Unbiased(calibrator=cal, threshold_update_P_Y=thr).allocate(lul=lul, tm=tm, lul_origin=origin)
    print(f"u={u} fit {t1-t0:.1f}s alloc {time.time()-t1:.1f}s", flush=True)
for _, r in tr.iterrows():
    print(int(r["from"]), int(r["to"]), "quota", int(r.quota), "allocated", int(np.sum((np.asarray(origin) == r["from"]) & (np.asarray(lul) == r["to"]))))
print("PROBE OK")
