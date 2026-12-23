#!/usr/bin/env python3
"""Install the R packages of rproject.toml from r2u (apt binaries via bspm), and the git and path
dependencies (evoland.plus at its pinned commit, evolandexp) from source, their dependencies again
from r2u. Paths are relative to rproject.toml, as for rv. rv's own options (force_source, the
repositories) do not apply: r2u builds everything against the system libraries it installs.

Usage: install_rproject_via_r2u.py <rproject.toml>
"""

import shutil
import subprocess
import sys
import tempfile
import tomllib
from pathlib import Path

with open(sys.argv[1], "rb") as f:
    deps = tomllib.load(f)["project"]["dependencies"]

cran, git, local = [], [], []
for dep in deps:
    if isinstance(dep, str):
        cran.append(dep)
    elif "git" in dep:
        git.append(dep)
    elif "path" in dep:
        local.append(dep)
    else:
        cran.append(dep["name"])
# base R packages are not on CRAN
cran = sorted(set(cran) - {"methods", "stats", "utils", "tools", "parallel", "grid"})


def r(code):
    subprocess.run(["Rscript", "-e", code], check=True)


def install_source(src, suggests=False):
    deps_arg = "TRUE" if suggests else "NA"
    r(f"remotes::install_deps({src!r}, dependencies = {deps_arg}, upgrade = 'never')")
    subprocess.run(["R", "CMD", "INSTALL", "--no-docs", src], check=True)


r(f"install.packages(c({', '.join(repr(p) for p in cran + ['remotes'])}))")
# git dependencies: clone at the pinned ref, dependencies from r2u, then install. (remotes'
# install_github goes through the GitHub API and its rate limit; install_git cannot resolve a
# bare commit hash with ls-remote.)
for dep in git:
    ref = dep.get("commit") or dep.get("tag") or dep.get("branch")
    src = tempfile.mkdtemp()
    subprocess.run(["git", "clone", "--quiet", dep["git"], src], check=True)
    if ref:
        subprocess.run(["git", "-C", src, "checkout", "--quiet", ref], check=True)
    install_source(src, suggests=dep.get("install_suggestions", False))
    shutil.rmtree(src)
for dep in local:
    install_source(
        str(Path(sys.argv[1]).parent / dep["path"]),
        suggests=dep.get("install_suggestions", False),
    )
# fail the build if anything is missing
r(
    f"missing <- setdiff(c({', '.join(repr(p) for p in cran)}, {', '.join(repr(d['name']) for d in git + local)}), "
    "rownames(installed.packages())); if (length(missing)) stop('not installed: ', toString(missing))"
)
