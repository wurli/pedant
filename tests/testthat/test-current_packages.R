local_pkg <- function(description, namespace = NULL, env = parent.frame()) {
  dir <- tempfile("pkg")
  dir.create(dir)
  do.call(on.exit, list(bquote(unlink(.(dir), recursive = TRUE)), add = TRUE), envir = env)
  writeLines(c("Package: foo", "Version: 1.0", description), file.path(dir, "DESCRIPTION"))
  if (!is.null(namespace)) {
    writeLines(namespace, file.path(dir, "NAMESPACE"))
  }
  dir
}

test_that("current_packages() reads the package in `dir`", {
  skip_if_not_installed("pkgload")
  pkg <- local_pkg("Imports: tools")
  # Call from outside any package so only `dir` can identify the package
  old <- setwd(tempdir())
  on.exit(setwd(old), add = TRUE)

  expect_true(is_dev_context(pkg))
  expect_equal(current_packages(pkg, base_packages = NULL), c("tools", "base"))
})

test_that("current_packages() never returns R from Depends", {
  skip_if_not_installed("pkgload")
  pkg <- local_pkg(c("Depends: R (>= 4.1)", "Imports: tools"))

  expect_equal(
    current_packages(pkg, base_packages = NULL, include_types = c("Imports", "Depends")),
    c("tools", "base")
  )
})

test_that("calls to wholly imported packages stay unqualified", {
  skip_if_not_installed("pkgload")
  skip_if_not_installed("dplyr")
  pkg <- local_pkg("Imports: dplyr", "import(dplyr)")

  expect_true("filter" %in% imported_functions(pkg))
  expect_equal(
    add_double_colons("filter(df, x > 1)", current_packages(pkg), imported_functions(pkg)),
    "filter(df, x > 1)"
  )
})

test_that("import(except = ) leaves the excluded functions qualifiable", {
  skip_if_not_installed("pkgload")
  skip_if_not_installed("dplyr")
  pkg <- local_pkg("Imports: dplyr", c("import(dplyr, except = filter)", "importFrom(tools, file_ext)"))

  imported <- imported_functions(pkg)
  expect_false("filter" %in% imported)
  expect_true(all(c("select", "file_ext") %in% imported))
  expect_equal(
    add_double_colons("filter(df, x > 1)", current_packages(pkg), imported),
    "stats::filter(df, x > 1)"
  )
})

test_that("imported_functions() warns about wholly imported packages that are missing", {
  skip_if_not_installed("pkgload")
  pkg <- local_pkg("Imports: tools", c("import(notapkg123)", "importFrom(tools, file_ext)"))

  expect_warning(imported <- imported_functions(pkg), "notapkg123")
  expect_identical(imported, "file_ext")
})
