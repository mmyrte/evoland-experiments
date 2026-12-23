#!/bin/bash
# probe-commit.sh COMMIT [thr]: export clumpy at COMMIT and try Calibrator.fit + Unbiased.allocate on
# the Fig. 2 landscape (probe.py). Needs PY, EKDE_SRC, HYPERCLIP_SRC (env.sh), CLUMPY_GIT, CMP_DATA, WORK.
# PROBE_SELECTOR=default uses the Calibrator's own feature selector instead of the pass-through one.
set -u
HERE=$(cd "$(dirname "$0")" && pwd)
c=$1; d=$WORK/probe${TAG:-}/$c; rm -rf "$d"; mkdir -p "$d/src" "$d/work"
git -C "$CLUMPY_GIT" archive "$c" clumpy | tar -x -C "$d/src"
find "$d/src" -name __pycache__ -prune -exec rm -rf {} +
cd "$d/work" && OPENBLAS_NUM_THREADS=1 PYTHONPATH=$d/src:$EKDE_SRC:$HYPERCLIP_SRC timeout ${TMO:-900} "$PY" "$HERE/probe.py" "$CMP_DATA" ${2:-0.01} > "$d/log.txt" 2>&1
echo "$c exit $? : $(tail -1 "$d/log.txt")"
