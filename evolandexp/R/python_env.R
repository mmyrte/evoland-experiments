#' Python Environment of the Repository
#'
#' `project_python()`: the interpreter of the uv project at the repository root, which `uv sync`
#' installs in `.venv`, or wherever `UV_PROJECT_ENVIRONMENT` points.
#'
#' `cluinpy_repo()`: a clone of CLUinPy (nomisthomsen/CLUinPy) at a fixed commit, made on first
#' use. It can't be a dependency in `pyproject.toml`, because its `setup.py` packages nothing and
#' its modules import each other by bare name; the caller puts `cluinpy_pythonpath()` on
#' `PYTHONPATH` instead. Its own dependencies are in `pyproject.toml`.
#'
#' @param dir Directory of the clone; the default is git-ignored.
#' @param repo Path of the clone.
#' @return A path; `cluinpy_pythonpath()`: a value for `PYTHONPATH`.
#' @export
project_python <- function() {
  file.path(Sys.getenv("UV_PROJECT_ENVIRONMENT", ".venv"), "bin", "python")
}

CLUINPY_COMMIT <- "7d18dfe1919e5e7a75516ed24c5c78c1d8612cdc"

#' @rdname project_python
#' @export
cluinpy_repo <- function(dir = file.path(".cache", "CLUinPy")) {
  if (!dir.exists(file.path(dir, ".git"))) {
    dir.create(dirname(dir), recursive = TRUE, showWarnings = FALSE)
    status <- system2("git", c("clone", "--quiet", "https://github.com/nomisthomsen/CLUinPy", dir))
    stopifnot("could not clone CLUinPy" = status == 0L)
  }
  head <- system2("git", c("-C", dir, "rev-parse", "HEAD"), stdout = TRUE)
  if (head != CLUINPY_COMMIT) {
    system2("git", c("-C", dir, "fetch", "--quiet", "origin"))
    status <- system2("git", c("-C", dir, "checkout", "--quiet", CLUINPY_COMMIT))
    stopifnot("could not check out the pinned CLUinPy commit" = status == 0L)
  }
  normalizePath(dir)
}

#' @rdname project_python
#' @export
cluinpy_pythonpath <- function(repo) {
  paste(file.path(repo, "src"), file.path(repo, "src", "suitability"), sep = ":")
}
