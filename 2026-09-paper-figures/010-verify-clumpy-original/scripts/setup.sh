#!/bin/bash
# setup.sh: build the 2022 environment of the original clumpy under $WORK.
#   CLUMPY_GIT  a clone of mmyrte/clumpy with the grafted history (branch grafted/main), which
#               holds the original clumpy, ekde and hyperclip commits with their SHAs
#   WORK        where the sources and the venv go
# Writes $WORK/env.sh to source before launch.sh / probe-commit.sh.
set -eu
: "${CLUMPY_GIT:?}" "${WORK:?}"
CLUMPY_COMMIT=${CLUMPY_COMMIT:-d398ffd}     # clumpy 2022-09-24, last commit that runs end to end
EKDE_COMMIT=${EKDE_COMMIT:-23827e0}         # ekde 2022-11-28 (= PyPI 0.0.8 apart from the bounds format)
HYPERCLIP_COMMIT=${HYPERCLIP_COMMIT:-b538fa4}  # hyperclip 2022-01-21 (0.2.4)
mkdir -p "$WORK/src"
git -C "$CLUMPY_GIT" archive "$CLUMPY_COMMIT" clumpy | tar -x -C "$(mkdir -p "$WORK/src/clumpy-$CLUMPY_COMMIT" && echo "$WORK/src/clumpy-$CLUMPY_COMMIT")"
find "$WORK/src/clumpy-$CLUMPY_COMMIT" -name __pycache__ -prune -exec rm -rf {} +   # the repo tracks .pyc files
for x in ekde:$EKDE_COMMIT hyperclip:$HYPERCLIP_COMMIT; do
  n=${x%%:*}; c=${x#*:}; mkdir -p "$WORK/src/$n-$c"
  git -C "$CLUMPY_GIT" archive "$c" | tar -x -C "$WORK/src/$n-$c"
done
# Python 3.8 and the versions of Mazy's 2022 environment (ekde's pip log: numpy 1.22.3, scipy 1.8.0,
# pandas 1.4.2, joblib 1.1.0); Cython < 3 compiles the original .pyx unchanged (language_level 2)
uv venv -q -p 3.8 "$WORK/venv38"
VIRTUAL_ENV="$WORK/venv38" uv pip install -q numpy==1.22.3 scipy==1.8.0 pandas==1.4.2 joblib==1.1.0 \
  scikit-learn==1.1.1 scikit-image==0.19.2 matplotlib==3.5.2 tqdm rasterio==1.2.10 "cython<3"
for d in "$WORK/src/ekde-$EKDE_COMMIT" "$WORK/src/hyperclip-$HYPERCLIP_COMMIT"; do
  (cd "$d" && "$WORK/venv38/bin/python" setup.py build_ext --inplace > build.log 2>&1)
done
cat > "$WORK/env.sh" <<EOT
export PY=$WORK/venv38/bin/python CLUMPY_SRC=$WORK/src/clumpy-$CLUMPY_COMMIT EKDE_SRC=$WORK/src/ekde-$EKDE_COMMIT HYPERCLIP_SRC=$WORK/src/hyperclip-$HYPERCLIP_COMMIT
EOT
echo "written $WORK/env.sh"
