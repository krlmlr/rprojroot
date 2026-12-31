#' File paths relative to the root of a directory hierarchy
#'
#' `find_root_file()` is a wrapper around [find_root()]
#' that appends an arbitrary number of path components to the root using [base::file.path()].
#'
#' This function operates on the notion of relative paths.
#' The `...` argument is expected to contain a path relative to the root.
#' If the first path component passed to `...` is already an absolute path,
#' the `criterion` and `path` arguments are ignored,
#' and `...` is forwarded to [file.path()].
#'
#' The path components are used as is:
#' they are joined with [file.path()], and neither normalized nor checked for existence.
#' An empty string yields a doubled separator: `find_root_file("a", "", "b")` ends in `a//b`.
#' Existing separators and `..` components are kept.
#' A zero-length argument such as `NULL` or `character()` is not dropped:
#' among arguments of length one, it makes the result `character(0)`.
#' For a tidy path, clean up the components before the call or pass the result on:
#' `fs::path_tidy()` removes doubled separators, `fs::path_norm()` also resolves `..`,
#' and [normalizePath()] does both for a path that exists.
#'
#' `find_package_root_file()` uses the [is_r_package] criterion.
#' It also finds a package that lives in a subdirectory of a multi-language repository,
#' e.g., a repository that contains an R package, a Python package and a JavaScript library side by side.
#' The paths are then relative to the directory of the package, not to the root of the repository.
#' See [criteria] for the directories consulted.
#'
#' @param criterion `[root_criterion]`\cr
#'   A criterion, one of the predefined [criteria]
#'   or created by [root_criterion()].
#'   Will be coerced using [as_root_criterion()].
#' @param path `[character(1)]`\cr
#'   The start directory.
#' @param ... `[character]`\cr
#'   Further path components passed to [file.path()] as is, see "Details".
#'   All arguments must be the same length or length one, the latter are recycled.
#' @return The normalized path of the root as specified by the search criteria,
#'   with the additional path components appended.
#'   Throws an error if no root is found.
#'
#' @examples
#' \dontrun{
#' find_package_root_file("tests", "testthat.R")
#' has_file("DESCRIPTION", "^Package: ")$find_file
#' has_file("DESCRIPTION", "^Package: ")$make_fix_file(".")
#' }
#'
#' @seealso [find_root()] [utils::glob2rx()] [base::file.path()]
#'
#' @export
find_root_file <- function(..., criterion, path = ".") {
  if (!missing(..1)) {
    abs <- is_absolute_path(..1)
    if (all(abs)) {
      return(path(...))
    }
    if (any(abs)) {
      stop("Combination of absolute and relative paths not supported.", call. = FALSE)
    }
  }

  root <- find_root(criterion = criterion, path = path)
  path(root, ...)
}
