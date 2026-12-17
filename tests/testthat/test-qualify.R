local_file <- function(lines, ext = ".R", dir = tempfile("qualify"), env = parent.frame()) {
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  do.call(on.exit, list(bquote(unlink(.(dir), recursive = TRUE)), add = TRUE), envir = env)
  path <- tempfile("file", tmpdir = dir, fileext = ext)
  writeLines(lines, path)
  path
}

test_that("qualify_text() matches add_double_colons()", {
  code <- "filter(df, x > 1) %>% select(y)"
  expect_identical(qualify_text(code, "dplyr"), add_double_colons(code, "dplyr"))
})

test_that("qualify_file() uses the packages a script attaches", {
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

  # A second run must not change the result of the first
  for (i in 1:2) suppressMessages(qualify_dir(pkg))
  expect_identical(
    readLines(file.path(pkg, "R", "a.R"))[1],
    "methods::setGeneric('arrange', function(x) standardGeneric('arrange'))"
  )
  expect_identical(readLines(file.path(pkg, "R", "b.R")), "use <- function(df) arrange(lag(df))")
  expect_identical(readLines(file.path(pkg, "tests", "test.R")), "lag(1:3)")
})
