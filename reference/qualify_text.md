# Qualify function calls in text, files, directories and packages

These functions add `pkg::` to function calls in the same way as
[`add_double_colons()`](https://wurli.github.io/pedant/reference/add_double_colons.md).
`qualify_text()` returns the transformed text. `qualify_file()`,
`qualify_dir()` and `qualify_pkg()` rewrite files in place.

## Usage

``` r
qualify_text(
  text,
  use_packages = current_packages(),
  ignore_functions = imported_functions()
)

qualify_file(path, use_packages = NULL, ignore_functions = NULL)

qualify_dir(
  path = ".",
  use_packages = NULL,
  ignore_functions = NULL,
  recursive = TRUE
)

qualify_pkg(pkg = ".", use_packages = NULL, ignore_functions = NULL)
```

## Arguments

- text:

  Code to transform, as a character vector.

- use_packages:

  A character vector of package names, in order of precedence. For the
  file functions, `NULL` infers the packages for each file.

- ignore_functions:

  Functions to leave unchanged. For the file functions, `NULL` infers
  them for files in a package.

- path:

  For `qualify_file()`, paths to files. For `qualify_dir()`, a
  directory.

- recursive:

  Whether to process subdirectories.

- pkg:

  Path to a package.

## Value

`qualify_text()` returns the transformed `text`. The other functions
invisibly return a data frame with the columns `file` and `changed`.
`changed` is `NA` for skipped files.

## Details

R scripts (`.R`) are transformed whole. In R Markdown and Quarto files
(`.Rmd`, `.Rmarkdown`, `.qmd`) only R code chunks are transformed, all
chunks of a document together. Chunks that cannot be parsed are skipped
with a warning. `qualify_dir()` skips `renv` and `packrat` directories.
`qualify_pkg()` transforms the files in the package's `R` directory.

When `use_packages` is `NULL`, the packages are inferred for each file
and reported in a message, as code that can be passed to `use_packages`:

- For files in a package's `R` directory, the packages from
  [`current_packages()`](https://wurli.github.io/pedant/reference/current_packages.md)
  are used.

- For other files, the packages attached by
  [`library()`](https://rdrr.io/r/base/library.html),
  [`require()`](https://rdrr.io/r/base/library.html) and
  `pacman::p_load()` calls in the file are used, followed by the default
  packages. A later call takes precedence, as on the search path. Files
  that call [`source()`](https://rdrr.io/r/base/source.html), attach
  packages by variable or attach them with other functions, such as
  `librarian::shelf()`, are skipped with a warning, because their
  packages can't be inferred.

Other files of the same project and R's startup profiles
(`Rprofile.site` and the nearest `.Rprofile`, else `~/.Rprofile`, with
the files they source) may attach further packages before a script runs.
A call that only one such package exports, and base does not, is
qualified with it. A call that such a package could mask, such as
[`filter()`](https://dplyr.tidyverse.org/reference/filter.html) from
stats when `.Rprofile` attaches dplyr, is left unchanged with a warning.
Packages attached in the current R session can also leave a call
unchanged, but never decide its prefix. The project is the nearest
directory with `.git`, `DESCRIPTION`, an `.Rproj` file, `renv.lock`,
`_quarto.yml` or `.here` below the home directory.

In all files of a package, imported functions, see
[`imported_functions()`](https://wurli.github.io/pedant/reference/current_packages.md),
and the functions that the package defines are left unchanged.

## Examples

``` r
qualify_text("filter(mtcars, mpg > 20)", use_packages = "dplyr")
#> [1] "dplyr::filter(mtcars, mpg > 20)"

script <- tempfile(fileext = ".R")
writeLines(c("library(dplyr)", "filter(mtcars, mpg > 20)"), script)
qualify_file(script)
#> Inferred `use_packages`. Pass it explicitly to silence this message:
#> * /tmp/RtmpdtPjOX/file1b5f24a28afa.R: use_packages = c("dplyr", "datasets", "utils", "grDevices", "graphics", "stats", "methods", "base")
readLines(script)
#> [1] "library(dplyr)"                  "dplyr::filter(mtcars, mpg > 20)"
```
