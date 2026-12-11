pkg_path <- function(...) normalizePath(file.path(...), winslash = "/")

# The monorepo fixtures live inside rprojroot itself,
# so a failed search there would find rprojroot's own DESCRIPTION.
# This creates an isolated hierarchy with an R package in `subdir`,
# and optionally an RStudio project file with the lines in `rproj`.
local_monorepo <- function(rproj = NULL, subdir = "pkg-r", .env = parent.frame()) {
  dir <- withr::local_tempdir(.local_envir = .env)
  dir.create(file.path(dir, subdir), recursive = TRUE)
  writeLines("Package: isolated", file.path(dir, subdir, "DESCRIPTION"))
  if (!is.null(rproj)) {
    writeLines(c("Version: 1.0", rproj), file.path(dir, "isolated.Rproj"))
  }
  normalizePath(dir, winslash = "/")
}

# Detected at run time: is a file created in lower case also found in upper case?
is_case_insensitive_fs <- function() {
  dir <- withr::local_tempdir()
  file.create(file.path(dir, "probe"))
  file.exists(file.path(dir, "PROBE"))
}
