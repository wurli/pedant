test_that("add_double_colons works", {

  expect_equal(
    add_double_colons("mtcars %>% filter(mpg > 21)", "dplyr"),
    "mtcars %>% dplyr::filter(mpg > 21)"
  )

  expect_equal(
    add_double_colons("`%>%`(1:3, sum)", "dplyr"),
    "dplyr::`%>%`(1:3, sum)"
  )

  expect_equal(
    add_double_colons("`intersect`()", "dplyr"),
    "dplyr::`intersect`()"
  )

  expect_equal(
    add_double_colons("tibble(x = 1); anotherPkg::some_fun()", "dplyr"),
    "dplyr::tibble(x = 1); anotherPkg::some_fun()"
  )

  expect_equal(
    add_double_colons("utils::as.roman(12)", "utils"),
    "utils::as.roman(12)"
  )

  expect_warning(
    add_double_colons("tibble(x = 1); some_fun()", "dplyr"),
    "Couldn't find packages exporting 1 function\\(s\\): `some_fun\\(\\)`"
  )
  
})

test_that("member calls keep their names and still qualify calls in arguments", {
  input <- "helper$alias(1); helper $\t`alias`(alias(model)); stats::alias(model)"
  expected <- "helper$alias(1); helper $\t`alias`(stats::alias(model)); stats::alias(model)"

  expect_identical(add_double_colons(input, "stats"), expected)
  expect_no_warning(add_double_colons("helper$\ncustom_method(1)", "stats"))
})

test_that("strings and comments stay unchanged", {
  code <- 'x <- "filter(y)" # filter() rows'
  expect_identical(add_double_colons(code, "dplyr"), code)

  code <- 'gsub(":?\\n(\\n|.)+", "", x)'
  expect_identical(add_double_colons(code, c("dplyr", "base")), code)
})

test_that("names are matched whole", {
  expect_identical(
    add_double_colons("col2rgb('red'); rgb(1, 0, 0)", "grDevices"),
    "grDevices::col2rgb('red'); grDevices::rgb(1, 0, 0)"
  )
  expect_warning(
    out <- add_double_colons("map2(x, y, f); p.adjust(p)", c("dplyr", "stats")),
    "`map2\\(\\)`"
  )
  expect_identical(out, "map2(x, y, f); stats::p.adjust(p)")
})

test_that("positions account for tabs and multibyte characters", {
  expect_identical(
    add_double_colons("\tfilter(x);\t\tselect(y)", "dplyr"),
    "\tdplyr::filter(x);\t\tdplyr::select(y)"
  )
  skip_if_not(l10n_info()$`UTF-8`)
  expect_identical(
    add_double_colons("\u00e9 <- 1; filter(\u00e9)", "dplyr"),
    "\u00e9 <- 1; dplyr::filter(\u00e9)"
  )
})

test_that("keywords, slots and namespaced calls are not treated as calls", {
  expect_no_warning(
    out <- add_double_colons(
      "if (a) b else (c); for (i in (1:3)) i; function(x) x",
      "dplyr"
    )
  )
  expect_identical(out, "if (a) b else (c); for (i in (1:3)) i; function(x) x")
  expect_identical(
    add_double_colons("obj@filter(x); dplyr:::filter(x)", "dplyr"),
    "obj@filter(x); dplyr:::filter(x)"
  )
})

test_that("functions bound in the code are left alone within their scope", {
  code <- "filter <- function(x) x\nfilter(1)\nf <- function(select) select(1)"
  expect_no_warning(out <- add_double_colons(code, "dplyr"))
  expect_identical(out, code)

  expect_identical(
    add_double_colons(
      "top <- function(df, n = 5) head(df, n)\nsummarise(df, k = n())",
      c("dplyr", "utils")
    ),
    "top <- function(df, n = 5) utils::head(df, n)\ndplyr::summarise(df, k = dplyr::n())"
  )
  expect_identical(
    add_double_colons("g <- function() { lag <- function(x) x; lag(1) }; lag(2)", "dplyr"),
    "g <- function() { lag <- function(x) x; lag(1) }; dplyr::lag(2)"
  )
  # Assigned values may be functions, e.g. aliases of masked functions
  code <- "filter <- dplyr::filter\nfilter(df, x > 1)\ncount <- Vectorize(function(x) 1)\ncount(x)"
  expect_identical(add_double_colons(code, c("stats", "dplyr", "base")), code)
})

test_that("ignored functions do not trigger warnings", {
  expect_no_warning(
    out <- add_double_colons("my_fun(); filter(x)", "dplyr", ignore_functions = "my_fun")
  )
  expect_identical(out, "my_fun(); dplyr::filter(x)")
})

test_that("every element of a character vector is transformed", {
  expect_identical(
    add_double_colons(c("x <- filter(df)\ny <- 1", "select(x)", ""), "dplyr"),
    c("x <- dplyr::filter(df)\ny <- 1", "dplyr::select(x)", "")
  )
  expect_identical(add_double_colons(character(), "dplyr"), character())
})

test_that("incomplete selections are qualified from their tokens", {
  expect_identical(
    add_double_colons("df %>%\n  filter(x) %>%", "dplyr"),
    "df %>%\n  dplyr::filter(x) %>%"
  )
  expect_identical(
    add_double_colons("  a = lag(x),\n  b = lead(y),", "dplyr"),
    "  a = dplyr::lag(x),\n  b = dplyr::lead(y),"
  )
  expect_identical(
    add_double_colons("} else {\n  select(y)\n}", "dplyr"),
    "} else {\n  dplyr::select(y)\n}"
  )
  expect_identical(
    add_double_colons("f <- function(lag) {\n  lag(1)", "dplyr"),
    "f <- function(lag) {\n  lag(1)"
  )
  expect_error(add_double_colons("'a(b)", "dplyr"), "Can't parse `code`")
  expect_error(add_double_colons("$alias(1)", "stats"), "Can't parse `code`")
})

test_that("CRLF line endings and the keep.parse.data option are handled", {
  expect_identical(
    add_double_colons("x <- 1\r\nfilter(df)", "dplyr"),
    "x <- 1\r\ndplyr::filter(df)"
  )
  op <- options(keep.parse.data = FALSE)
  on.exit(options(op), add = TRUE)
  expect_identical(add_double_colons("filter(df)", "dplyr"), "dplyr::filter(df)")
})

test_that("calls in model formulas stay unchanged and lambdas are qualified", {
  expect_identical(
    add_double_colons("lm(y ~ x + offset(log(n)), d)", "stats"),
    "stats::lm(y ~ x + offset(log(n)), d)"
  )
  expect_identical(
    add_double_colons("case_when(x > 1 ~ lag(x)); across(a:b, ~ lag(.x, ..1))", "dplyr"),
    "dplyr::case_when(x > 1 ~ lag(x)); dplyr::across(a:b, ~ dplyr::lag(.x, ..1))"
  )
  expect_identical(
    add_double_colons("across(a, ~ lm(y ~ s(.x)))", c("dplyr", "stats")),
    "dplyr::across(a, ~ stats::lm(y ~ s(.x)))"
  )
  # Formulas in incomplete selections are found from the tokens
  expect_identical(
    add_double_colons("f <- y ~ x\ndf %>%\n  filter(a) %>%", "dplyr"),
    "f <- y ~ x\ndf %>%\n  dplyr::filter(a) %>%"
  )
  expect_identical(
    add_double_colons("fit <- lm(y ~ x + offset(z),\n  data = filter(d, ok)) %>%", c("dplyr", "stats")),
    "fit <- stats::lm(y ~ x + offset(z),\n  data = dplyr::filter(d, ok)) %>%"
  )
})

test_that("mgcv smooths stay unqualified", {
  skip_if_not_installed("mgcv")
  expect_identical(
    add_double_colons("gam(y ~ s(x) + te(a, b), data = d)", "mgcv"),
    "mgcv::gam(y ~ s(x) + te(a, b), data = d)"
  )
})
