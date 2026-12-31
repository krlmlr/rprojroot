# File paths relative to the root of a directory hierarchy

`find_root_file()` is a wrapper around
[`find_root()`](https://rprojroot.r-lib.org/dev/reference/find_root.md)
that appends an arbitrary number of path components to the root using
[`base::file.path()`](https://rdrr.io/r/base/file.path.html).

## Usage

``` r
find_root_file(..., criterion, path = ".")

find_rstudio_root_file(..., path = ".")

find_package_root_file(..., path = ".")

find_remake_root_file(..., path = ".")

find_testthat_root_file(..., path = ".")
```

## Arguments

- ...:

  `[character]`  
  Further path components passed to
  [`file.path()`](https://rdrr.io/r/base/file.path.html) as is, see
  "Details". All arguments must be the same length or length one, the
  latter are recycled.

- criterion:

  `[root_criterion]`  
  A criterion, one of the predefined
  [criteria](https://rprojroot.r-lib.org/dev/reference/criteria.md) or
  created by
  [`root_criterion()`](https://rprojroot.r-lib.org/dev/reference/root_criterion.md).
  Will be coerced using
  [`as_root_criterion()`](https://rprojroot.r-lib.org/dev/reference/root_criterion.md).

- path:

  `[character(1)]`  
  The start directory.

## Value

The normalized path of the root as specified by the search criteria,
with the additional path components appended. Throws an error if no root
is found.

## Details

This function operates on the notion of relative paths. The `...`
argument is expected to contain a path relative to the root. If the
first path component passed to `...` is already an absolute path, the
`criterion` and `path` arguments are ignored, and `...` is forwarded to
[`file.path()`](https://rdrr.io/r/base/file.path.html).

The path components are used as is: they are joined with
[`file.path()`](https://rdrr.io/r/base/file.path.html), and neither
normalized nor checked for existence. An empty string yields a doubled
separator: `find_root_file("a", "", "b")` ends in `a//b`. Existing
separators and `..` components are kept. A zero-length argument such as
`NULL` or [`character()`](https://rdrr.io/r/base/character.html) is not
dropped: among arguments of length one, it makes the result
`character(0)`. For a tidy path, clean up the components before the call
or pass the result on:
[`fs::path_tidy()`](https://fs.r-lib.org/reference/path_tidy.html)
removes doubled separators,
[`fs::path_norm()`](https://fs.r-lib.org/reference/path_math.html) also
resolves `..`, and
[`normalizePath()`](https://rdrr.io/r/base/normalizePath.html) does both
for a path that exists.

## See also

[`find_root()`](https://rprojroot.r-lib.org/dev/reference/find_root.md)
[`utils::glob2rx()`](https://rdrr.io/r/utils/glob2rx.html)
[`base::file.path()`](https://rdrr.io/r/base/file.path.html)

## Examples

``` r
if (FALSE) { # \dontrun{
find_package_root_file("tests", "testthat.R")
has_file("DESCRIPTION", "^Package: ")$find_file
has_file("DESCRIPTION", "^Package: ")$make_fix_file(".")
} # }
```
