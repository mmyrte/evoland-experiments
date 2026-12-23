#' Load the Source of evoland.plus
#'
#' The verification steps call internal functions of `evoland.plus`, so they load its source
#' instead of the installed package.
#'
#' @param path A checkout of the repository; default the environment variable `EVOLAND_PLUS_SRC`,
#'   or `../evoland.plus`.
#' @return The hash of its current commit.
#' @export
load_evoland_source <- function(path = Sys.getenv("EVOLAND_PLUS_SRC", "../evoland.plus")) {
  path <- normalizePath(path, mustWork = TRUE)
  pkgload::load_all(path, quiet = TRUE, export_all = TRUE, helpers = FALSE)
  system2("git", c("-C", path, "rev-parse", "HEAD"), stdout = TRUE)
}
