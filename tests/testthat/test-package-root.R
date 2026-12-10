test_that("a DESCRIPTION without a `Package:` field is not a package", {
  dir <- withr::local_tempdir()
  file.create(file.path(dir, "DESCRIPTION"))
  dir.create(file.path(dir, "pkg-r"))
  file.create(file.path(dir, "pkg-r", "DESCRIPTION"))
  expect_error(
    find_package_root_file(path = dir),
    "No root directory found"
  )
})

test_that("package at the root wins over a well-known subdirectory", {
  expect_equal(
    find_package_root_file(path = "monorepo-root-wins"),
    pkg_path("monorepo-root-wins")
  )
  expect_equal(
    find_package_root_file(path = "monorepo-root-wins/pkg-r"),
    pkg_path("monorepo-root-wins", "pkg-r")
  )
})

test_that("package in a well-known subdirectory is found", {
  expect_equal(
    find_package_root_file(path = "monorepo"),
    pkg_path("monorepo", "pkg-r")
  )
  expect_equal(
    find_package_root_file("DESCRIPTION", path = "monorepo"),
    pkg_path("monorepo", "pkg-r", "DESCRIPTION")
  )
})

test_that("package is found from a sibling directory", {
  expect_equal(
    find_package_root_file(path = "monorepo/js"),
    pkg_path("monorepo", "pkg-r")
  )
  expect_equal(
    find_root(is_r_package, "monorepo/js"),
    pkg_path("monorepo", "pkg-r")
  )
})

test_that("all interfaces to the criterion return the package directory", {
  root <- pkg_path("monorepo", "pkg-r")

  expect_equal(find_root(is_r_package, "monorepo"), root)
  expect_equal(find_root(criteria$is_r_package, "monorepo"), root)
  expect_equal(find_root_file(criterion = is_r_package, path = "monorepo"), root)
  expect_equal(is_r_package$find_file(path = "monorepo"), root)
  expect_equal(
    is_r_package$find_file("R", "code.R", path = "monorepo"),
    file.path(root, "R", "code.R")
  )

  fix_file <- is_r_package$make_fix_file("monorepo")
  expect_equal(fix_file(), root)
  expect_equal(fix_file("DESCRIPTION"), file.path(root, "DESCRIPTION"))

  fix_file <- criteria$is_r_package$make_fix_file("monorepo", subdir = "R")
  expect_equal(fix_file("code.R"), file.path(root, "R", "code.R"))
})

test_that("get_root_desc() describes the repository root and the package", {
  expect_equal(
    get_root_desc(is_r_package, "monorepo"),
    "contains an R package in a subdirectory `pkg-r`, `r`, or `R`"
  )
  expect_equal(
    get_root_desc(is_r_package, "monorepo-rproj"),
    "contains an RStudio project file with a 'PackagePath:' field pointing to an R package"
  )
  expect_equal(
    get_root_desc(is_r_package, find_root(is_r_package, "monorepo")),
    "contains a file 'DESCRIPTION' with contents matching '^Package: '"
  )

  dir <- withr::local_tempdir()
  expect_error(get_root_desc(is_r_package, dir), "path is not a root")
})

test_that("well-known subdirectories are consulted in order", {
  expect_equal(
    find_package_root_file(path = "monorepo-priority"),
    pkg_path("monorepo-priority", "pkg-r")
  )
})

test_that("each well-known subdirectory is found under its own name", {
  for (subdir in c("pkg-r", "r", "R")) {
    dir <- local_monorepo(subdir = subdir)
    expect_equal(find_package_root_file(path = dir), file.path(dir, subdir))
  }
})

test_that("other subdirectories are not consulted", {
  dir <- local_monorepo(subdir = "rpkg")
  expect_error(find_package_root_file(path = dir), "No root directory found")
})

test_that("an ordinary package with an `R` directory is its own root", {
  dir <- withr::local_tempdir()
  writeLines("Package: ordinary", file.path(dir, "DESCRIPTION"))
  dir.create(file.path(dir, "R"))
  file.create(file.path(dir, "R", "code.R"))
  dir <- pkg_path(dir)

  expect_equal(find_package_root_file(path = dir), dir)
  expect_equal(find_package_root_file(path = file.path(dir, "R")), dir)
  expect_equal(
    get_root_desc(is_r_package, dir),
    "contains a file 'DESCRIPTION' with contents matching '^Package: '"
  )
})

test_that("`PackagePath:` wins over a well-known subdirectory", {
  expect_equal(
    find_package_root_file(path = "monorepo-rproj"),
    pkg_path("monorepo-rproj", "rkeops")
  )
})

test_that("`PackagePath:` can name a nested directory", {
  dir <- local_monorepo(rproj = "PackagePath: bindings/r-pkg", subdir = "bindings/r-pkg")
  expect_equal(
    find_package_root_file(path = dir),
    file.path(dir, "bindings", "r-pkg")
  )
  expect_equal(
    find_package_root_file(path = file.path(dir, "bindings")),
    file.path(dir, "bindings", "r-pkg")
  )
})

test_that("`PackagePath:` can point outside the project directory", {
  dir <- local_monorepo(subdir = "rpkg")
  dir.create(file.path(dir, "ide"))
  writeLines(
    c("Version: 1.0", "PackagePath: ../rpkg"),
    file.path(dir, "ide", "ide.Rproj")
  )
  expect_equal(
    find_package_root_file(path = file.path(dir, "ide")),
    file.path(dir, "rpkg")
  )
})

test_that("an empty `PackagePath:` is ignored", {
  dir <- local_monorepo(rproj = "PackagePath: ")
  expect_no_warning(path <- find_package_root_file(path = dir))
  expect_equal(path, file.path(dir, "pkg-r"))
})

test_that("a `PackagePath:` without a package warns and falls back", {
  expect_warning(
    path <- find_package_root_file(path = "monorepo-bad-rproj"),
    "Ignoring 'PackagePath: does-not-exist'"
  )
  expect_equal(path, pkg_path("monorepo-bad-rproj", "pkg-r"))
})

test_that("more than one .Rproj file warns and is skipped", {
  expect_warning(
    path <- find_package_root_file(path = "monorepo-two-rproj"),
    "expected at most one, found 2"
  )
  expect_equal(path, pkg_path("monorepo-two-rproj", "pkg-r"))
})

test_that("more than one .Rproj file without `PackagePath:` does not warn", {
  dir <- local_monorepo(rproj = "BuildType: Package")
  writeLines("Version: 1.0", file.path(dir, "other.Rproj"))
  expect_no_warning(path <- find_package_root_file(path = dir))
  expect_equal(path, file.path(dir, "pkg-r"))
})

test_that("a redirect target is only checked for a DESCRIPTION file", {
  # No recursion: `r` is not a package, its own subdirectories are not consulted.
  dir <- local_monorepo(subdir = "r/pkg-r")
  expect_error(find_package_root_file(path = dir), "No root directory found")
  expect_equal(
    find_package_root_file(path = file.path(dir, "r")),
    file.path(dir, "r", "pkg-r")
  )
})

test_that("has_file() gives the historical behavior", {
  criterion <- has_file("DESCRIPTION", contents = "^Package: ")

  dir <- local_monorepo(rproj = "PackagePath: pkg-r")
  expect_error(find_root(criterion, dir), "No root directory found")
  expect_error(criterion$find_file(path = dir), "No root directory found")
  expect_equal(find_root(criterion, file.path(dir, "pkg-r")), file.path(dir, "pkg-r"))
  expect_equal(find_root(is_r_package, dir), file.path(dir, "pkg-r"))

  expect_equal(find_root(criterion, "monorepo-root-wins"), pkg_path("monorepo-root-wins"))
  expect_identical(criterion$desc, is_r_package$desc[[1]])
})

test_that("composite criteria keep the order of their components", {
  dir <- local_monorepo()
  dir.create(file.path(dir, ".git"))
  dir.create(file.path(dir, "js"))

  # All test functions are tried for a directory before moving on to its parent,
  # the first match decides if the root is that directory or the one it points to.
  expect_equal(find_root(is_r_package | is_git_root, dir), file.path(dir, "pkg-r"))
  expect_equal(find_root(is_git_root | is_r_package, dir), dir)
  expect_equal(find_root(is_r_package | is_git_root, file.path(dir, "js")), file.path(dir, "pkg-r"))
  expect_equal(find_root(is_git_root | is_r_package, file.path(dir, "js")), dir)

  expect_equal(
    get_root_desc(is_git_root | is_r_package, dir),
    "contains a directory '.git'"
  )
  expect_equal(
    get_root_desc(is_r_package | is_git_root, dir),
    "contains an R package in a subdirectory `pkg-r`, `r`, or `R`"
  )
})

test_that("no package anywhere is an error", {
  dir <- withr::local_tempdir()
  expect_error(
    find_package_root_file(path = dir),
    "No root directory found"
  )
})

test_that("absolute paths are passed through", {
  expect_equal(
    find_package_root_file("/absolute", path = "not-a-package"),
    "/absolute"
  )
})

test_that("a test function can name the root in an attribute", {
  dir <- withr::local_tempdir()
  dir.create(file.path(dir, "a", "b"), recursive = TRUE)
  dir.create(file.path(dir, "elsewhere"))
  file.create(file.path(dir, "a", "marker"))
  dir <- pkg_path(dir)

  criterion <- root_criterion(
    function(path) {
      if (file.exists(file.path(path, "marker"))) {
        structure(TRUE, root = file.path(dirname(path), "elsewhere"))
      } else {
        FALSE
      }
    },
    "has a marker file next to the root"
  )

  elsewhere <- file.path(dir, "elsewhere")
  expect_equal(find_root(criterion, file.path(dir, "a", "b")), elsewhere)
  expect_equal(criterion$find_file("x", path = file.path(dir, "a")), file.path(elsewhere, "x"))
  expect_equal(criterion$make_fix_file(file.path(dir, "a"))("x"), file.path(elsewhere, "x"))
  expect_equal(
    get_root_desc(criterion, file.path(dir, "a")),
    "has a marker file next to the root"
  )
  expect_error(get_root_desc(criterion, elsewhere), "path is not a root")
  expect_error(find_root(criterion, elsewhere), "No root directory found")
})

test_that("a string returned by a test function is not a root", {
  dir <- withr::local_tempdir()
  criterion <- root_criterion(function(path) "elsewhere", "returns a string")
  expect_error(find_root(criterion, dir), "not interpretable as logical")
})

test_that("test functions can be evaluated directly by external callers", {
  top <- pkg_path("monorepo")
  root <- find_root(is_r_package, top)

  # As in the here package
  at_top <- vapply(is_r_package$testfun, function(f) f(top), logical(1L))
  expect_identical(at_top, c(FALSE, FALSE, TRUE))
  expect_true(any(at_top))

  at_root <- vapply(is_r_package$testfun, function(f) f(root), logical(1L))
  expect_identical(at_root, c(TRUE, FALSE, FALSE))
  expect_true(any(at_root))

  for (result in list(
    is_r_package$testfun[[2]](pkg_path("monorepo-rproj")),
    is_r_package$testfun[[3]](top)
  )) {
    expect_true(isTRUE(result))
    expect_true(if (result) TRUE else FALSE)
  }
  expect_identical(
    attr(is_r_package$testfun[[2]](pkg_path("monorepo-rproj")), "root"),
    pkg_path("monorepo-rproj", "rkeops")
  )
  expect_identical(attr(is_r_package$testfun[[3]](top), "root"), root)
})

test_that("r_package_subdirs()", {
  expect_identical(r_package_subdirs(), c("^pkg-r$", "^[rR]$"))
})

test_that("an `R` directory with a package is returned under its real name", {
  dir <- local_monorepo(subdir = "R")
  root <- find_package_root_file(path = dir)
  expect_identical(root, file.path(dir, "R"))
  expect_identical(basename(root), "R")
})

test_that("`r` wins over `R` if both exist", {
  skip_if(is_case_insensitive_fs(), "File system is not case-sensitive")

  dir <- local_monorepo(subdir = "R")
  dir.create(file.path(dir, "r"))
  writeLines("Package: lower", file.path(dir, "r", "DESCRIPTION"))
  expect_identical(find_package_root_file(path = dir), file.path(dir, "r"))

  # A directory that is not a package does not hide the other one
  unlink(file.path(dir, "r", "DESCRIPTION"))
  expect_identical(find_package_root_file(path = dir), file.path(dir, "R"))
})
