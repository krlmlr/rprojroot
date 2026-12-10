# Test functions for the `is_r_package` criterion, which is defined in root.R

# Well-known subdirectories that may hold the R package of a multi-language repository,
# in the order in which they are consulted.
# The convention is shared with the pkgdepends package.
r_package_subdirs <- function() {
  c("pkg-r", "r", "R")
}

is_r_package_dir <- function(path) {
  isTRUE(is_r_package$testfun[[1]](path))
}

# Returns the directory named by the `PackagePath:` field
# of the single .Rproj file in `path` if it is an R package, or FALSE
rproj_package_root <- function(path) {
  package_path <- rproj_package_path(path)
  if (is.null(package_path)) {
    return(FALSE)
  }

  candidate <- file.path(path, package_path)
  if (is_r_package_dir(candidate)) {
    return(normalizePath(candidate, winslash = "/", mustWork = TRUE))
  }

  warning("Ignoring 'PackagePath: ", package_path, "' in ", path,
    ": no 'DESCRIPTION' file with a 'Package:' field found in that directory.",
    call. = FALSE
  )
  FALSE
}

# Returns the first well-known subdirectory of `path` that is an R package, or FALSE
subdir_package_root <- function(path) {
  # Matching against the directory listing gives exact case
  # on case-insensitive file systems, too:
  # an ordinary `R/` directory is not mistaken for `r`.
  subdirs <- intersect(r_package_subdirs(), list.files(path))

  for (subdir in subdirs) {
    candidate <- file.path(path, subdir)
    if (is_r_package_dir(candidate)) {
      return(normalizePath(candidate, winslash = "/", mustWork = TRUE))
    }
  }

  FALSE
}

# Returns the `PackagePath:` field of the single .Rproj file in `path`, or NULL
rproj_package_path <- function(path) {
  rproj_files <- list.files(path, pattern = "[.]Rproj$", full.names = TRUE)
  rproj_files <- rproj_files[!dir.exists(rproj_files)]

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

# Returns the non-empty `PackagePath:` field of an .Rproj file, or NULL
read_package_path <- function(rproj_file) {
  lines <- readLines(rproj_file, warn = FALSE)
  lines <- grep("^PackagePath:", lines, value = TRUE)

  if (length(lines) == 0) {
    return(NULL)
  }

  package_path <- trimws(sub("^PackagePath:", "", lines[[1]]))

  if (package_path == "") {
    return(NULL)
  }

  package_path
}
