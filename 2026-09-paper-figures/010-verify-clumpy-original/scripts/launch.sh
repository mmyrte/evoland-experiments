#!/bin/bash
# launch.sh VARIANT NPROC NTOTAL [SEED1]: realisations SEED1..SEED1+NTOTAL-1 (default 1..NTOTAL)
# split over NPROC processes, each in its own working directory under $OUT/work.
# Environment: PY (python of the 2022 venv), CLUMPY_SRC, EKDE_SRC, HYPERCLIP_SRC (source trees
# with the cython extensions built in place), DATA (exported landscape), OUT (output dir).
set -eu
export OPENBLAS_NUM_THREADS=1 OMP_NUM_THREADS=1 MKL_NUM_THREADS=1
HERE=$(cd "$(dirname "$0")" && pwd)
: "${PY:?}" "${CLUMPY_SRC:?}" "${EKDE_SRC:?}" "${HYPERCLIP_SRC:?}" "${DATA:?}" "${OUT:?}"
V=$1; NP=$2; NT=$3; S1=${4:-1}; per=$(( (NT + NP - 1) / NP ))
for k in $(seq 0 $((NP-1))); do
  s0=$(( S1 + k * per )); n=$(( NT - k*per < per ? NT - k*per : per ))
  [ $n -le 0 ] && continue
  d=$OUT/work/$V-$S1-$k; mkdir -p $d
  (cd $d && PYTHONPATH=$CLUMPY_SRC:$EKDE_SRC:$HYPERCLIP_SRC "$PY" "$HERE/run_orig.py" allocate "$DATA" "$d" "$V" $s0 $n > $d/log.txt 2>&1) &
done
wait
echo "done $V"
