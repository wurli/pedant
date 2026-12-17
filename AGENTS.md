# AGENTS.md

Instructions for coding agents that work on pedant.

## Purpose

pedant rewrites R code so that function calls name their package, for
example [`filter()`](https://rdrr.io/r/stats/filter.html) becomes
[`dplyr::filter()`](https://dplyr.tidyverse.org/reference/filter.html).
A rewrite must never change what the code does. When pedant cannot tell
which function a call refers to, it leaves the call unchanged and warns.

## Layout

- `R/add_double_colons.R` holds
  [`add_double_colons()`](https://wurli.github.io/pedant/reference/add_double_colons.md),
  the RStudio addin and the engine `qualify_calls()`. The engine reads
  the tokens of
  [`utils::getParseData()`](https://rdrr.io/r/utils/getParseData.html).
  It skips strings, comments, `pkg::fun()`, `obj$fun()`, `obj@fun()`,
  names that the code binds itself and calls inside model formulas.
- `R/qualify.R` holds
  [`qualify_text()`](https://wurli.github.io/pedant/reference/qualify_text.md),
  [`qualify_file()`](https://wurli.github.io/pedant/reference/qualify_text.md),
  [`qualify_dir()`](https://wurli.github.io/pedant/reference/qualify_text.md)
  and
  [`qualify_pkg()`](https://wurli.github.io/pedant/reference/qualify_text.md).
  It reads R Markdown and Quarto chunks and infers the packages of each
  file.
- `R/current_packages.R` reads the package context from `DESCRIPTION`
  and `NAMESPACE`.
- `tests/testthat/` has one test file per R file.
- `man/`, `NAMESPACE` and `README.md` are generated. Edit the roxygen
  comments and `README.Rmd` instead.

## Commands

Run these from the package root in a UTF-8 locale. Tests with non-ASCII
input are skipped otherwise.

``` sh
Rscript -e 'devtools::test()'
Rscript -e 'devtools::document()'
Rscript -e 'devtools::build_readme()'
R CMD build . && R CMD check --no-manual --as-cran pedant_*.tar.gz
Rscript -e 'pkgdown::check_pkgdown()'
```

`devtools::document()` may rewrite the roxygen version field in
`DESCRIPTION`. Leave that change out of unrelated commits.

## Rules for code

- Keep `Imports` empty. Package code uses base R and utils. It calls
  pkgload and rstudioapi from `Suggests` only after
  [`requireNamespace()`](https://rdrr.io/r/base/ns-load.html).
- Packages that tests use go in `Suggests`. Tests may assume dplyr, as
  the existing tests do. Tests that use any other package, such as mgcv,
  call `skip_if_not_installed()` first.
- `DESCRIPTION` declares no minimum R version. Do not use the native
  pipe `|>` or the lambda syntax `\(x)` in package code or test code.
  They may appear inside strings that tests parse.
- The output of the engine may differ from its input only by inserted
  `pkg::` prefixes. It must parse whenever the input parses.
- Prefer leaving a call unchanged with a warning over a guess. A wrong
  prefix changes behaviour silently, while a missing prefix does not.
  For the same reason, packages attached in the current session may only
  leave calls unchanged.
- Functions that rewrite files keep byte order marks, line endings and a
  missing final newline.

## Tests

- Write the regression test first and confirm that it fails on `main`.
- Tests that infer packages call `local_profiles()` from
  `test-qualify.R`, so the tester’s own `.Rprofile` does not count. Do
  not rely on packages attached in the test session.
- For changes to the engine, also run it over the R sources of a few
  CRAN packages. Check that every output parses and that its tokens
  equal the input apart from inserted `pkg::` prefixes.

## Pull requests

- Keep each pull request to one area, such as one function or one file.
  Stack dependent work and say which pull request comes first.
- Describe the problem, its effect on users, the change and the commands
  you ran with their results. Link the issue.
- State that an AI assistant helped.
