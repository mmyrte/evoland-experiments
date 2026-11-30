"""Collect the original clumpy's realisations (OUT/work/*/post_*.npy, stats_*.csv) into
OUT/orig-changes.csv (variant, seed, cell 1-based, post; changed cells only) and OUT/orig-stats.csv.
usage: collect.py DATA_DIR OUT_DIR [PREFIX]  (PREFIX "orig" by default; "clumpy" for run_repaired.py output)"""
import glob, os, re, sys
import numpy as np, pandas as pd
D, OUT = sys.argv[1], sys.argv[2]
PREFIX = sys.argv[3] if len(sys.argv) > 3 else "orig"
land = pd.read_csv(os.path.join(D, "landscape.csv")).sort_values("cell")
ant = land["lulc2"].to_numpy()
rows, stats = [], []
for f in sorted(glob.glob(os.path.join(OUT, "work", "*", "post_*.npy"))):
    m = re.match(r"post_(.+)_(\d+)_(\d+)\.npy", os.path.basename(f))
    v, s0 = m.group(1), int(m.group(2))
    P = np.load(f)
    for i in range(P.shape[0]):
        ch = np.flatnonzero(P[i] != ant)
        rows.append(pd.DataFrame({"variant": v, "seed": s0 + i, "cell": ch + 1, "post": P[i, ch]}))
    stats.append(pd.read_csv(f.replace("post_", "stats_").replace(".npy", ".csv")))
pd.concat(rows).to_csv(os.path.join(OUT, f"{PREFIX}-changes.csv"), index=False)
st = pd.concat(stats)
st.to_csv(os.path.join(OUT, f"{PREFIX}-stats.csv"), index=False)
print(st.groupby("variant").seed.nunique())
