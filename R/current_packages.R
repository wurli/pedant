get_imports <- function(dir = ".") {

  if (!requireNamespace("pkgload", quietly = TRUE)) {
    return(NULL)
  }

  imports <- tryCatch(
    pkgload::parse_ns_file(dir)$imports,
    error = function(e) NULL
  )

  if (is.null(imports)) return(NULL)

  # `import(pkg)` gives "pkg", `import(pkg, except = ...)` gives
  # `list("pkg", except = ...)` and `importFrom(pkg, ...)` gives
  # `list("pkg", ...)`
  is_import_from <- vapply(
    imports,
    function(x) length(x) > 1 && !identical(names(x)[2], "except"),
    logical(1)
  )

  list(
    packages  = vapply(imports[!is_import_from], `[[`, character(1), 1),
    functions = unlist(lapply(imports[is_import_from], `[[`, 2)),
    except    = lapply(imports[!is_import_from], function(x) {
      if (is.list(x)) x$except else NULL
    })
  )

}

get_dependencies <- function(dir = ".",
                             types = c("Imports", "Depends", "Suggests",
                                       "Enhances", "LinkingTo")) {


  if (!requireNamespace("pkgload", quietly = TRUE)) {
    return(NULL)
  }

  types <- match.arg(types, several.ok = TRUE)

  deps <- tryCatch(
    pkgload::pkg_desc(dir)$get_deps(),
    error = function(e) NULL
  )

  if (is.null(deps)) return(NULL)

  deps$package[deps$type %in% types & deps$package != "R"]

}

#' @rdname current_packages
#' @export
is_dev_context <- function(dir = ".") {
  if (!requireNamespace("pkgload", quietly = TRUE)) return(FALSE)
  tryCatch(
    {
      pkgload::pkg_name(dir)
      TRUE
    },
    error = function(e) FALSE
  )
}

imported_packages <- function(dir = ".") {
  get_imports(dir)$packages
}

dev_context_pkgs <- function(dir = ".", types = "Imports") {
  setdiff(get_dependencies(dir, types), imported_packages(dir))
}

loaded_packages <- function() {
  search_path <- search()
  out <- search_path[grepl("^package:", search_path)]
  sub("^package:", "", out)
}

#' @rdname current_packages
#' @export
imported_functions <- function(dir = ".") {
  imports <- get_imports(dir)
  installed <- vapply(
    imports$packages, function(pkg) nzchar(system.file(package = pkg)), logical(1)
  )
  if (!all(installed)) {
    warning(
      "Can't list the exports of these imported packages, which are not installed: ",
      paste(imports$packages[!installed], collapse = ", "),
      call. = FALSE
    )
  }
  # Functions from wholly imported packages take precedence over the default
  # packages inside a package namespace, so they must stay unqualified too
  wholly_imported <- Map(
    function(pkg, except) setdiff(getNamespaceExports(pkg), except),
    imports$packages[installed],
    imports$except[installed]
  )
  unique(c(imports$functions, unlist(wholly_imported, use.names = FALSE)))
}

#' Get packages from the current context
#'
#' These functions find the packages/functions to use when running
#' `add_double_colons()`.
#'
#' - `current_packages()` first checks if the current context is package
#' development. If it is, then it returns the packages which are listed in the
#' package `DESCRIPTION` as dependencies, but will not return any packages also
#' listed as imports in the package `NAMESPACE`. If the current context is not
#' package development, the currently attached packages (as given by `search()`)
#' are used. Note that if `{pkgload}` is not installed then the latter option is
#' always used.
#' - `imported_functions()` looks for a package `NAMESPACE` file and returns the
#' names of all imported functions, including every export of a package
#' imported with `import(pkg)`. If a `NAMESPACE` file is not found, or if
#' `{pkgload}` is not installed, `NULL` is returned.
#'
#' @param dir The directory to inspect. Package files are found in `dir` or
#'   in one of its parent directories.
#' @param base_packages Default packages to include
#' @param include_types The types of package imports to return if the current
#'   context is package development. Should be a subset of
#'   `c("Imports", "Depends", "Suggests", "Enhances", "LinkingTo")`
#'
#' @export
current_packages <- function(dir = ".",
                             base_packages = getOption("defaultPackages"),
                             include_types = "Imports") {

  out <- if (is_dev_context(dir)) {
    dev_context_pkgs(dir, include_types)
  } else {
    loaded_packages()
  }

  unique(c(out, base_packages, "base"))

}
