# Test functions for the `is_r_package` criterion, which is defined in root.R

# Well-known subdirectories that may hold the R package of a multi-language repository:
# `pkg-r`, `r`, and `R`, as regular expressions in the order in which they are consulted.
# The convention is shared with the pkgdepends package.
r_package_subdirs <- function() {
  c("^pkg-r$", "^[rR]$")
}

# The names matched by `r_package_subdirs()`, for a cheap check before listing a directory
r_package_subdir_names <- function() {
  c("pkg-r", "r", "R")
}

is_r_package_dir <- function(path) {
  isTRUE(is_r_package$testfun[[1]](path))
}

# A match of a test function for a root that differs from the directory tested
redirect_root <- function(root) {
  structure(TRUE, root = normalizePath(root, winslash = "/", mustWork = TRUE))
}

# Returns the directory named by the `PackagePath:` field
# of the single .Rproj file in `path` if it is an R package, as a redirecting match, or FALSE
rproj_package_root <- function(path) {
  package_path <- rproj_package_path(path)
  if (is.null(package_path)) {
    return(FALSE)
  }

  if (is_absolute_path(package_path)) {
    candidate <- package_path
  } else {
    candidate <- file.path(path, package_path)
  }

  if (is_r_package_dir(candidate)) {
    return(redirect_root(candidate))
  }

  warning("Ignoring 'PackagePath: ", package_path, "' in ", path,
    ": no 'DESCRIPTION' file with a 'Package:' field found in that directory.",
    call. = FALSE
  )
  FALSE
}

# Returns the first well-known subdirectory of `path` that is an R package,
# as a redirecting match, or FALSE
subdir_package_root <- function(path) {
  # This runs for every directory of every hierarchy searched:
  # a few stats rule out almost all of them without listing the directory.
  candidates <- file.path(path, r_package_subdir_names(), "DESCRIPTION")
  if (!any(file.exists(candidates))) {
    return(FALSE)
  }

  # Matching against the directory listing considers each directory once
  # under its real name, on case-insensitive file systems, too.
  # Reverse order in the C locale puts `r` before `R`, independent of collation.
  entries <- list.files(path, pattern = paste(r_package_subdirs(), collapse = "|"))
  entries <- sort(entries, method = "radix", decreasing = TRUE)
  subdirs <- lapply(r_package_subdirs(), grep, entries, value = TRUE)

  for (subdir in unlist(subdirs)) {
    candidate <- file.path(path, subdir)
    if (is_r_package_dir(candidate)) {
      return(redirect_root(candidate))
    }
  }

  FALSE
}

# Returns the `PackagePath:` field of the single .Rproj file in `path`, or NULL
rproj_package_path <- function(path) {
  rproj_files <- list_files(path, "[.]Rproj$")

  package_paths <- unlist(lapply(rproj_files, read_package_path))

  if (length(rproj_files) > 1) {
    # This runs for every directory of every hierarchy searched,
    # project files that do not point to a package are none of our business.
    if (length(package_paths) > 0) {
      warning("Ignoring the RStudio project files in ", path,
        ": expected at most one, found ", length(rproj_files), ".",
        call. = FALSE
      )
    }
    return(NULL)
  }

  package_paths
}

# Returns the non-empty `PackagePath:` field of an .Rproj file, or NULL.
# A file that cannot be read has no such field:
# a criterion must not fail or warn because of an unrelated file in the hierarchy.
read_package_path <- function(rproj_file) {
  lines <- tryCatch(
    suppressWarnings(readLines(rproj_file, warn = FALSE)),
    error = function(e) character()
  )

  # The contents are matched as bytes, the file may be in any encoding
  lines <- grep("^PackagePath:", lines, value = TRUE, useBytes = TRUE)

  if (length(lines) == 0) {
    return(NULL)
  }

  package_path <- sub(
    "^PackagePath:[ \t]*(.*?)[ \t\r]*$", "\\1", lines[[1]],
    perl = TRUE, useBytes = TRUE
  )
  # Not marked as bytes: the value is passed on to the file system as is
  Encoding(package_path) <- "unknown"

  if (!nzchar(package_path)) {
    return(NULL)
  }

  package_path
}
