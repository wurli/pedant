local_file <- function(lines, ext = ".R", dir = tempfile("qualify"), env = parent.frame()) {
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  do.call(on.exit, list(bquote(unlink(.(dir), recursive = TRUE)), add = TRUE), envir = env)
  path <- tempfile("file", tmpdir = dir, fileext = ext)
  writeLines(lines, path)
  path
}

# Point R's startup profiles at `lines`, so the tester's own profiles don't count
local_profiles <- function(lines = NULL, env = parent.frame()) {
  old <- Sys.getenv(c("R_PROFILE", "R_PROFILE_USER"), unset = NA)
  user <- tempfile("Rprofile")
  if (!is.null(lines)) writeLines(lines, user)
  Sys.setenv(R_PROFILE = tempfile("Rprofile.site"), R_PROFILE_USER = user)
  do.call(on.exit, list(bquote({
    for (var in names(.(old))) {
      if (is.na(.(old)[[var]])) Sys.unsetenv(var) else do.call(Sys.setenv, as.list(.(old)[var]))
    }
  }), add = TRUE), envir = env)
  invisible(user)
}

test_that("qualify_text() matches add_double_colons()", {
  code <- "filter(df, x > 1) %>% select(y)"
  expect_identical(qualify_text(code, "dplyr"), add_double_colons(code, "dplyr"))
})

test_that("qualify_file() uses the packages a script attaches", {
  local_profiles()
  script <- local_file(c("library(dplyr)", "mtcars %>% filter(mpg > 20)", "x[, 1]"))

  expect_message(out <- qualify_file(script), 'use_packages = c\\("dplyr"')
  expect_identical(out, data.frame(file = script, changed = TRUE))
  expect_identical(
    readLines(script),
    c("library(dplyr)", "mtcars %>% dplyr::filter(mpg > 20)", "x[, 1]")
  )
  expect_false(suppressMessages(qualify_file(script))$changed)
})

test_that("qualify_file() keeps line endings and a missing final newline", {
  script <- local_file("")
  writeBin(charToRaw("filter(x)\r\nselect(y)"), script)

  qualify_file(script, use_packages = "dplyr")
  expect_identical(
    rawToChar(readBin(script, "raw", 100)),
    "dplyr::filter(x)\r\ndplyr::select(y)"
  )
})

test_that("qualify_file() only changes R chunks of markdown files", {
  doc <- local_file(c(
    "Use filter() here.",
    "```{r setup, echo = FALSE}",
    "filter(df)",
    "```",
    "```{python}",
    "filter(df)",
    "```",
    "```{r}",
    "this is not R",
    "```"
  ), ext = ".Rmd")

  expect_warning(qualify_file(doc, use_packages = "dplyr"), "Skipped the chunk at line 8")
  expect_identical(readLines(doc)[c(1, 3, 6, 9)], c(
    "Use filter() here.", "dplyr::filter(df)", "filter(df)", "this is not R"
  ))
})

test_that("qualify_dir() processes R and markdown files and skips renv", {
  script <- local_file("filter(x)")
  dir <- dirname(script)
  writeLines(c("```{r}", "filter(x)", "```"), file.path(dir, "doc.qmd"))
  dir.create(file.path(dir, "renv"))
  writeLines("filter(x)", file.path(dir, "renv", "activate.R"))
  writeLines("filter(", file.path(dir, "broken.R"))

  expect_warning(out <- qualify_dir(dir, use_packages = "dplyr"), "Skipped .*broken[.]R")
  out <- out[order(basename(out$file)), ]
  expect_identical(basename(out$file), sort(c("broken.R", "doc.qmd", basename(script))))
  expect_identical(out$changed, c(NA, TRUE, TRUE))
  expect_identical(readLines(file.path(dir, "doc.qmd"))[2], "dplyr::filter(x)")
  expect_identical(readLines(file.path(dir, "renv", "activate.R")), "filter(x)")
})

test_that("qualify_pkg() leaves imports and the package's own functions alone", {
  skip_if_not_installed("pkgload")
  pkg <- tempfile("pkg")
  dir.create(file.path(pkg, "R"), recursive = TRUE)
  on.exit(unlink(pkg, recursive = TRUE), add = TRUE)
  writeLines(c("Package: foo", "Version: 1.0", "Imports: dplyr"), file.path(pkg, "DESCRIPTION"))
  writeLines("importFrom(dplyr, select)", file.path(pkg, "NAMESPACE"))
  writeLines("helper <- function(df) filter(df, x > 1)", file.path(pkg, "R", "a.R"))
  writeLines("main <- function(df) select(helper(df), y)", file.path(pkg, "R", "b.R"))

  expect_message(qualify_pkg(pkg), 'use_packages = c\\("dplyr"')
  expect_identical(
    readLines(file.path(pkg, "R", "a.R")),
    "helper <- function(df) dplyr::filter(df, x > 1)"
  )
  expect_identical(
    readLines(file.path(pkg, "R", "b.R")),
    "main <- function(df) select(helper(df), y)"
  )
  expect_error(qualify_pkg(tempdir()), "must be a package directory")
})

test_that("markdown chunks are qualified together", {
  local_profiles()
  doc <- local_file(c(
    "```{r}", "library(dplyr)", "lag <- function(x) c(NA, x[-length(x)])", "```",
    "```{r, eval = FALSE}", "sketch(", "```",
    "```{r}", "lag(1:3)", "filter(df, x > 1)", "```"
  ), ext = ".qmd")

  expect_warning(
    expect_message(qualify_file(doc), 'use_packages = c\\("dplyr"'),
    "Skipped the chunk at line 5"
  )
  expect_identical(readLines(doc)[9:10], c("lag(1:3)", "dplyr::filter(df, x > 1)"))
})

test_that("scripts that attach packages indirectly are skipped", {
  local_profiles()
  sourced <- local_file(c("source('setup.R')", "filter(df, x > 1)"))
  dynamic <- local_file(c("pkg <- 'dplyr'", "library(pkg, character.only = TRUE)", "filter(df)"))
  mapped  <- local_file(c("invisible(lapply('dplyr', library, character.only = TRUE))", "filter(df)"))
  shelved <- local_file(c("librarian::shelf(dplyr)", "filter(df)"))

  warnings <- character()
  out <- withCallingHandlers(
    qualify_file(c(sourced, dynamic, mapped, shelved)),
    warning = function(w) {
      warnings <<- c(warnings, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  expect_match(warnings, "Can't infer the attached packages", all = TRUE)
  expect_match(warnings[1], "source\\(\\)")
  expect_match(warnings[2], "character.only")
  expect_match(warnings[3], "library as an argument")
  expect_match(warnings[4], "shelf\\(\\)")
  expect_identical(out$changed, rep(NA, 4))
  expect_identical(readLines(sourced)[2], "filter(df, x > 1)")
})

test_that("library() order and pacman::p_load() follow the search path", {
  local_profiles()
  script <- local_file(c(
    "library(dplyr)", "library(stats)", "pacman::p_load(tools)",
    "base::Negate(is.null)(1)", "filter(df)"
  ))

  expect_message(qualify_file(script), 'use_packages = c\\("tools", "dplyr", "datasets"')
  expect_identical(readLines(script)[5], "dplyr::filter(df)")
})

test_that("a byte order mark is kept", {
  script <- local_file("")
  writeBin(c(as.raw(c(0xef, 0xbb, 0xbf)), charToRaw("filter(x)\n")), script)

  qualify_file(script, use_packages = "dplyr")
  expect_identical(
    readBin(script, "raw", 100),
    c(as.raw(c(0xef, 0xbb, 0xbf)), charToRaw("dplyr::filter(x)\n"))
  )
})

test_that("package files keep calls to the package's own functions", {
  local_profiles()
  skip_if_not_installed("pkgload")
  pkg <- tempfile("pkg")
  dir.create(file.path(pkg, "R"), recursive = TRUE)
  dir.create(file.path(pkg, "tests"))
  on.exit(unlink(pkg, recursive = TRUE), add = TRUE)
  writeLines(c("Package: foo", "Version: 1.0", "Imports: dplyr, methods"), file.path(pkg, "DESCRIPTION"))
  writeLines(c(
    "setGeneric('arrange', function(x) standardGeneric('arrange'))",
    "lag <- function(x) x"
  ), file.path(pkg, "R", "a.R"))
  writeLines("use <- function(df) arrange(lag(df))", file.path(pkg, "R", "b.R"))
  writeLines("lag(1:3)", file.path(pkg, "tests", "test.R"))
  # The package itself is not installed and must not count as a rival
  writeLines("library(foo)", file.path(pkg, "vignette.Rmd"))

  # A second run must not change the result of the first
  for (i in 1:2) suppressMessages(qualify_dir(pkg))
  expect_identical(
    readLines(file.path(pkg, "R", "a.R"))[1],
    "methods::setGeneric('arrange', function(x) standardGeneric('arrange'))"
  )
  expect_identical(readLines(file.path(pkg, "R", "b.R")), "use <- function(df) arrange(lag(df))")
  expect_identical(readLines(file.path(pkg, "tests", "test.R")), "lag(1:3)")
})

test_that("packages attached elsewhere make conflicting calls ambiguous", {
  skip_if(any(c("package:dplyr", "package:tools") %in% search()))
  local_profiles(c(
    "library(dplyr)",
    "options(defaultPackages = c(getOption('defaultPackages'), 'tools'))"
  ))
  script <- local_file(c("mutate(df, y = lag(x))", "file_ext('a.R')"))

  expect_warning(
    suppressMessages(qualify_file(script)),
    "`lag\\(\\)` \\(stats or dplyr\\)"
  )
  expect_identical(readLines(script), c("dplyr::mutate(df, y = lag(x))", "tools::file_ext('a.R')"))
})

test_that("packages attached by other files of the project count", {
  local_profiles()
  helpers <- local_file("filter(df, x > 1)")
  writeLines(c("library(dplyr)", "source('helpers.R')"), file.path(dirname(helpers), "main.R"))

  expect_warning(
    suppressMessages(qualify_file(helpers)),
    "`filter\\(\\)` \\(stats or dplyr\\)"
  )
  expect_identical(readLines(helpers), "filter(df, x > 1)")
})

test_that("packages attached in the session can only leave calls unchanged", {
  local_profiles()
  skip_if("package:dplyr" %in% search())
  suppressPackageStartupMessages(library(dplyr))
  on.exit(detach("package:dplyr"), add = TRUE)
  script <- local_file(c("filter(df, x > 1)", "select(df, a)"))

  warnings <- character()
  withCallingHandlers(
    suppressMessages(qualify_file(script)),
    warning = function(w) {
      warnings <<- c(warnings, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  expect_match(warnings, "`filter\\(\\)` \\(stats or dplyr\\)", all = FALSE)
  expect_match(warnings, "Couldn't find packages exporting 1 function\\(s\\): `select\\(\\)`", all = FALSE)
  expect_identical(readLines(script), c("filter(df, x > 1)", "select(df, a)"))
})

test_that("profiles are followed into sourced files and base counts as a rival", {
  profile <- local_profiles("source('startup.R')")
  writeLines("library(dplyr)", file.path(dirname(profile), "startup.R"))
  on.exit(unlink(file.path(dirname(profile), "startup.R")), add = TRUE)
  script <- local_file(c("filter(df, x > 1)", "intersect(a, b)"))

  warnings <- character()
  withCallingHandlers(
    suppressMessages(qualify_file(script)),
    warning = function(w) {
      warnings <<- c(warnings, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  expect_match(warnings, "`filter\\(\\)` \\(stats or dplyr\\)")
  expect_match(warnings, "`intersect\\(\\)` \\(dplyr or base\\)")
  expect_identical(readLines(script), c("filter(df, x > 1)", "intersect(a, b)"))
})

test_that("unreadable project files and a home directory with .git are handled", {
  skip_on_os("windows")
  local_profiles()
  home <- tempfile("home")
  dir.create(file.path(home, ".git"), recursive = TRUE)
  dir.create(file.path(home, "project"))
  old <- Sys.getenv("HOME")
  Sys.setenv(HOME = home)
  on.exit({Sys.setenv(HOME = old); unlink(home, recursive = TRUE)}, add = TRUE)
  writeLines("library(dplyr)", file.path(home, "elsewhere.R"))
  script <- file.path(home, "project", "a.R")
  writeLines(c("filter(df, x > 1)"), script)
  file.symlink(file.path(home, "missing.R"), file.path(home, "project", "broken.R"))

  expect_identical(project_root(file.path(home, "project")), file.path(home, "project"))
  expect_message(out <- qualify_file(script), "use_packages")
  expect_identical(readLines(script), "stats::filter(df, x > 1)")
})

test_that("qualify_file() knows the packages that library(tidyverse) attaches", {
  skip_if_not_installed("dplyr")
  local_profiles()
  # A stand-in for tidyverse, so that the test doesn't need it installed
  pkg <- file.path(tempfile("meta"), "tidyverse")
  lib <- tempfile("lib")
  dir.create(file.path(pkg, "R"), recursive = TRUE)
  dir.create(lib)
  on.exit(unlink(c(dirname(pkg), lib), recursive = TRUE))
  writeLines(
    c("Package: tidyverse", "Version: 0.0.1", "Title: Stand-in", "Description: Stand-in.",
      "License: MIT", "Author: A", "Maintainer: A <a@example.com>"),
    file.path(pkg, "DESCRIPTION")
  )
  writeLines("", file.path(pkg, "NAMESPACE"))
  writeLines('core <- "dplyr"', file.path(pkg, "R", "attach.R"))
  utils::install.packages(pkg, lib = lib, repos = NULL, type = "source", quiet = TRUE)
  old <- .libPaths()
  on.exit(.libPaths(old), add = TRUE)
  .libPaths(c(lib, old))
  if ("tidyverse" %in% loadedNamespaces()) unloadNamespace("tidyverse")
  on.exit(unloadNamespace("tidyverse"), add = TRUE, after = FALSE)

  script <- local_file(c("library(tidyverse)", "filter(mtcars, mpg > 25)"))
  suppressMessages(qualify_file(script))

  expect_identical(readLines(script), c("library(tidyverse)", "dplyr::filter(mtcars, mpg > 25)"))
})
