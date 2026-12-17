# {pedant}

[pedant](https://wurli.github.io/pedant/) lets you quickly transform R
code to *pedantically* use explicit function calls instead of implicit,
either by running
[`add_double_colons()`](https://wurli.github.io/pedant/reference/add_double_colons.md)
or using the handy RStudio addin `"Make function calls explicit"`.

![RStudio addin demo](reference/figures/addin-demo.gif)

RStudio addin demo

# Installation

You can install the development version using

``` r

remotes::install_github("wurli/pedant")
```

# Usage

If you’re developing a package,
[pedant](https://wurli.github.io/pedant/) will look at the `DESCRIPTION`
and `NAMESPACE` files to work out which packages to use when making
functions explicit. Otherwise it will use the currently attached
packages, i.e. the ones already loaded using
[`library()`](https://rdrr.io/r/base/library.html). You can manually
specify the packages to look in using the `use_packages` argument to
[`add_double_colons()`](https://wurli.github.io/pedant/reference/add_double_colons.md):

``` r

library(dplyr, warn.conflicts = FALSE)

code <- 
 "mtcars %>%
    filter(mpg > 20) %>%
    summarise(across(everything(), n_distinct))"

# Code will be transformed to use the double-colon operator, but notice
# that `n_distinct` is not transformed as it is not followed by `()`
cat(add_double_colons(code))
```

``` R
## mtcars %>%
##     dplyr::filter(mpg > 20) %>%
##     dplyr::summarise(dplyr::across(dplyr::everything(), n_distinct))
```

## Files, directories and packages

[`qualify_file()`](https://wurli.github.io/pedant/reference/qualify_text.md),
[`qualify_dir()`](https://wurli.github.io/pedant/reference/qualify_text.md)
and
[`qualify_pkg()`](https://wurli.github.io/pedant/reference/qualify_text.md)
rewrite R scripts and the R chunks of R Markdown and Quarto files in
place. Unless you set `use_packages`, a script is qualified with the
packages it attaches with
[`library()`](https://rdrr.io/r/base/library.html) or
[`require()`](https://rdrr.io/r/base/library.html), and a file in a
package’s `R/` directory with the packages the package imports. A
message shows the packages used.

``` r

qualify_file("analysis.R")
qualify_dir("scripts")
qualify_pkg()
```

# Why?

Often, during package development I forget to use explicit function
calls and am then faced with the onerous task of cleaning up my own
code. I wrote this package so I can continue this bad habit.

# Related packages

[`add_double_colons()`](https://wurli.github.io/pedant/reference/add_double_colons.md)
qualifies calls in a block of R code in one pass.

- To list the functions and packages used in one or more files, use
  [funspotr](https://github.com/brshallo/funspotr).
- To add or remove namespace qualifiers from code or a function, use
  `scope()` or `unscope()` from
  [colonoscopy](https://github.com/TylerGrantSmith/colonoscopy).
- To review suggested prefixes interactively in RStudio and choose which
  package to use when a name is shared, use the addin from
  [prefixer](https://github.com/dreamRs/prefixer).

# Bug reports / feature requests

Please post these as issues on
[github](https://github.com/wurli/pedant/issues)
