# Test functions for the `is_r_package` criterion, which is defined in root.R

# Well-known subdirectories that may hold the R package of a multi-language repository,
# in the order in which they are consulted.
# Each element is named by the regular expression that is matched against a directory listing,
# and holds the names it matches, for a cheap check before listing a directory.
# Each pattern must match exactly the names listed for it:
# the existence check uses the names, the listing uses the patterns.
# The convention is shared with the pkgdepends package.
r_package_subdirs <- function() {
  list("^pkg-r$" = "pkg-r", "^[rR]$" = c("r", "R"))
}

# Checks the target of a redirect.
# A criterion must not fail or warn because of a file elsewhere in the hierarchy:
# a `DESCRIPTION` file that cannot be read, or a path that cannot be used, is not a package.
is_r_package_dir <- function(path) {
  isTRUE(tryCatch(
    suppressWarnings(is_r_package$testfun[[1]](path)),
    error = function(e) FALSE
  ))
}

# For the `PackagePath:` field, the result must not depend on the working directory:
# a path that is absolute only on Windows is a relative path elsewhere.
is_absolute_package_path <- function(x) {
  if (.Platform$OS.type == "windows") {
    is_absolute_path(x)
  } else {
    grepl("^[/~]", x, useBytes = TRUE)
  }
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

  # The value may be in any encoding.
  # Depending on the platform and the version of R, building the path can fail for it.
  candidate <- tryCatch(
    if (is_absolute_package_path(package_path)) {
      package_path
    } else {
      file.path(path, package_path)
    },
    error = function(e) NULL
  )

  if (!is.null(candidate) && is_r_package_dir(candidate)) {
    return(redirect_root(candidate))
  }

  # Bytes that are not valid in the native encoding are shown as `<xx>`
  shown <- tryCatch(
    iconv(package_path, to = "UTF-8", sub = "byte"),
    error = function(e) NA_character_
  )
  if (is.na(shown)) {
    shown <- "<invalid>"
  }
  if (is.null(candidate)) {
    warning("Ignoring 'PackagePath: ", shown, "' in ", path,
      ": cannot be used as a path in this session.",
      call. = FALSE
    )
    return(FALSE)
  }

  warning("Ignoring 'PackagePath: ", shown, "' in ", path,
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
  groups <- r_package_subdirs()
  candidates <- file.path(path, unlist(groups), "DESCRIPTION")
  if (!any(file.exists(candidates))) {
    return(FALSE)
  }

  # Matching against the directory listing considers each directory once
  # under its real name, on case-insensitive file systems, too.
  # The order within a group is that of its definition, independent of collation.
  entries <- list.files(path, pattern = paste(names(groups), collapse = "|"))
  subdirs <- lapply(names(groups), function(pattern) {
    matched <- grep(pattern, entries, value = TRUE)
    matched[order(match(matched, groups[[pattern]]))]
  })

  for (subdir in unlist(subdirs)) {
    candidate <- file.path(path, subdir)
    if (is_r_package_dir(candidate)) {
      return(redirect_root(candidate))
    }
  }

  FALSE
}

# Returns the `PackagePath:` field of the single .Rproj file in `path`, or NULL.
# Hidden files count, as for `is_rstudio_project`.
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
