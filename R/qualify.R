#' Qualify function calls in text, files, directories and packages
#'
#' These functions add `pkg::` to function calls in the same way as
#' [add_double_colons()]. `qualify_text()` returns the transformed text.
#' `qualify_file()`, `qualify_dir()` and `qualify_pkg()` rewrite files in place.
#'
#' R scripts (`.R`) are transformed whole. In R Markdown and Quarto files
#' (`.Rmd`, `.Rmarkdown`, `.qmd`) only R code chunks are transformed, all
#' chunks of a document together. Chunks that cannot be parsed are skipped with
#' a warning. `qualify_dir()` skips `renv` and `packrat` directories.
#' `qualify_pkg()` transforms the files in the package's `R` directory.
#'
#' When `use_packages` is `NULL`, the packages are inferred for each file and
#' reported in a message, as code that can be passed to `use_packages`:
#' - For files in a package's `R` directory, the packages from
#'   [current_packages()] are used.
#' - For other files, the packages attached by `library()`, `require()` and
#'   `pacman::p_load()` calls in the file are used, followed by the default
#'   packages. A later call takes precedence, as on the search path. Files that
#'   call `source()`, attach packages by variable or attach them with other
#'   functions, such as `librarian::shelf()`, are skipped with a warning,
#'   because their packages can't be inferred.
#'
#' Other files of the same project and R's startup profiles (`Rprofile.site`
#' and the nearest `.Rprofile`, else `~/.Rprofile`, with the files they source)
#' may attach further packages before a script runs. A call that only one such
#' package exports, and base does not, is qualified with it. A call that such a
#' package could mask, such as `filter()` from stats when `.Rprofile` attaches
#' dplyr, is left unchanged with a warning. Packages attached in the current R
#' session can also leave a call unchanged, but never decide its prefix. The
#' project is the nearest directory with `.git`, `DESCRIPTION`, an `.Rproj`
#' file, `renv.lock`, `_quarto.yml` or `.here` below the home directory.
#'
#' In all files of a package, imported functions, see [imported_functions()],
#' and the functions that the package defines are left unchanged.
#'
#' @param text Code to transform, as a character vector.
#' @param path For `qualify_file()`, paths to files. For `qualify_dir()`, a
#'   directory.
#' @param pkg Path to a package.
#' @param use_packages A character vector of package names, in order of
#'   precedence. For the file functions, `NULL` infers the packages for each
#'   file.
#' @param ignore_functions Functions to leave unchanged. For the file
#'   functions, `NULL` infers them for files in a package.
#' @param recursive Whether to process subdirectories.
#'
#' @return `qualify_text()` returns the transformed `text`. The other functions
#'   invisibly return a data frame with the columns `file` and `changed`.
#'   `changed` is `NA` for skipped files.
#' @export
#'
#' @examplesIf requireNamespace("dplyr", quietly = TRUE)
#' qualify_text("filter(mtcars, mpg > 20)", use_packages = "dplyr")
#'
#' script <- tempfile(fileext = ".R")
#' writeLines(c("library(dplyr)", "filter(mtcars, mpg > 20)"), script)
#' qualify_file(script)
#' readLines(script)
qualify_text <- function(text,
                         use_packages = current_packages(),
                         ignore_functions = imported_functions()) {
  qualify_calls(text, use_packages, ignore_functions)
}

#' @rdname qualify_text
#' @export
qualify_file <- function(path, use_packages = NULL, ignore_functions = NULL) {
  missing_files <- path[!file.exists(path)]
  if (length(missing_files) > 0) {
    stop("File(s) not found: ", paste(missing_files, collapse = ", "), call. = FALSE)
  }
  qualify_files(path, use_packages, ignore_functions)
}

#' @rdname qualify_text
#' @export
qualify_dir <- function(path = ".",
                        use_packages = NULL,
                        ignore_functions = NULL,
                        recursive = TRUE) {
  files <- list.files(
    path,
    pattern = "[.](R|Rmd|Rmarkdown|qmd)$",
    ignore.case = TRUE,
    recursive = recursive,
    full.names = TRUE
  )
  files <- files[!grepl("(^|/)(renv|packrat)/", files)]
  qualify_files(files, use_packages, ignore_functions)
}

#' @rdname qualify_text
#' @export
qualify_pkg <- function(pkg = ".", use_packages = NULL, ignore_functions = NULL) {
  if (!is_dev_context(pkg)) {
    stop("`pkg` must be a package directory. Is {pkgload} installed?", call. = FALSE)
  }
  pkg   <- pkgload::pkg_path(pkg)
  files <- list.files(file.path(pkg, "R"), pattern = "[.][Rr]$", full.names = TRUE)
  qualify_files(files, use_packages, ignore_functions)
}

qualify_files <- function(files, use_packages, ignore_functions) {

  inferred <- character()
  # Package contexts and project scans are shared by the files they cover
  pkg_contexts <- list()
  cache <- new.env(parent = emptyenv())

  changed <- vapply(files, function(file) {
    tryCatch(
      {
        pkgs   <- use_packages
        ignore <- ignore_functions
        context <- NULL
        if (is.null(pkgs) || is.null(ignore)) {
          pkg <- package_root(file)
          if (!is.null(pkg)) {
            pkg_contexts[[pkg]] <<- pkg_contexts[[pkg]] %||% package_context(pkg)
          }
          context <- file_context(file, pkg_contexts[[pkg %||% ""]], cache)
          pkgs    <- pkgs %||% context$use_packages
          ignore  <- ignore %||% context$ignore_functions
        }
        if (is.null(use_packages)) {
          inferred[file] <<- deparse_call(pkgs)
        } else {
          # Packages the user chose are not second-guessed
          context <- NULL
        }
        qualify_one_file(
          file, pkgs, ignore, context$attached, context$uncertain, context$maskers
        )
      },
      error = function(e) {
        warning("Skipped ", file, ": ", conditionMessage(e), call. = FALSE)
        NA
      }
    )
  }, logical(1), USE.NAMES = FALSE)

  if (length(inferred) > 0) {
    groups <- split(names(inferred), unname(inferred))
    where  <- vapply(groups, function(x) {
      if (length(x) > 3) paste(length(x), "files") else paste(x, collapse = ", ")
    }, character(1))
    message(
      "Inferred `use_packages`. Pass it explicitly to silence this message:\n",
      paste0("* ", where, ": use_packages = ", names(groups), collapse = "\n")
    )
  }

  invisible(data.frame(file = files, changed = changed))

}

qualify_one_file <- function(file, use_packages, ignore_functions,
                             attached = NULL, uncertain = NULL, maskers = NULL) {

  src   <- read_source(file)
  lines <- src$lines
  rows  <- unlist(code_rows(lines, file, warn = TRUE))

  if (length(rows) > 0) {
    # All chunks of a document are qualified together, so a function defined in
    # one chunk is known in the others
    lines[rows] <- withCallingHandlers(
      qualify_calls(
        lines[rows], use_packages, ignore_functions,
        allow_partial = FALSE, attached = attached, uncertain = uncertain,
        maskers = maskers
      ),
      warning = function(w) {
        warning(file, ": ", conditionMessage(w), call. = FALSE)
        invokeRestart("muffleWarning")
      }
    )
  }

  if (identical(lines, src$lines)) {
    return(FALSE)
  }

  # Keep the file's byte order mark, line endings and final newline
  text <- paste0(
    if (src$bom) "\ufeff",
    paste(lines, collapse = src$eol),
    if (src$final_eol) src$eol
  )
  writeBin(charToRaw(enc2utf8(text)), file)

  TRUE

}

read_source <- function(file) {
  bytes <- readBin(file, "raw", file.size(file))
  lines <- readLines(file, warn = FALSE, encoding = "UTF-8")
  if (length(lines) > 0) {
    lines[1] <- sub("^\ufeff", "", lines[1])
  }
  list(
    lines     = lines,
    bom       = length(bytes) >= 3 && identical(bytes[1:3], as.raw(c(0xef, 0xbb, 0xbf))),
    eol       = if (length(grepRaw("\r\n", bytes, fixed = TRUE)) > 0) "\r\n" else "\n",
    final_eol = length(bytes) > 0 && bytes[length(bytes)] == as.raw(10)
  )
}

# Chunk delimiters from knitr::all_patterns$md
chunk_begin <- "^[\t >]*```+\\s*\\{([a-zA-Z0-9_]+( *[ ,].*)?)\\}\\s*$"
chunk_end   <- "^[\t >]*```+\\s*$"

is_markdown <- function(file) {
  grepl("[.](Rmd|Rmarkdown|qmd)$", file, ignore.case = TRUE)
}

# Line ranges of the R code chunks in a markdown document
r_chunks <- function(lines) {
  starts <- which(grepl(chunk_begin, lines))
  engine <- sub("^[\t >]*```+\\s*\\{([a-zA-Z0-9_]+).*$", "\\1", lines[starts])
  starts <- starts[tolower(engine) == "r"]
  ends   <- which(grepl(chunk_end, lines))
  chunks <- lapply(starts, function(start) {
    end <- ends[ends > start][1]
    if (is.na(end) || end == start + 1) NULL else seq(start + 1, end - 1)
  })
  Filter(Negate(is.null), chunks)
}

# Line ranges of the code in a file that R can parse. A script must parse as a
# whole; a markdown chunk that does not parse is skipped.
code_rows <- function(lines, file, warn = FALSE, strict = TRUE) {
  if (!is_markdown(file)) {
    if (strict) parse(text = lines, keep.source = FALSE)
    return(list(seq_along(lines)))
  }
  chunks <- r_chunks(lines)
  ok <- vapply(chunks, function(rows) {
    !inherits(try(parse(text = lines[rows], keep.source = FALSE), silent = TRUE), "try-error")
  }, logical(1))
  if (warn && !all(ok)) {
    starts <- vapply(chunks[!ok], `[`, integer(1), 1) - 1L
    warning(sprintf(
      ngettext(
        length(starts),
        "Skipped the chunk at line %s of %s, which R can't parse",
        "Skipped the chunks at lines %s of %s, which R can't parse"
      ),
      paste(starts, collapse = ", "), file
    ), call. = FALSE)
  }
  chunks[ok]
}

# The root of the package that contains `file`, if any
package_root <- function(file) {
  dir <- dirname(normalizePath(file, winslash = "/"))
  if (is_dev_context(dir)) normalizePath(pkgload::pkg_path(dir), winslash = "/") else NULL
}

package_context <- function(pkg) {
  list(
    root             = pkg,
    name             = pkgload::pkg_name(pkg),
    use_packages     = current_packages(pkg),
    ignore_functions = c(imported_functions(pkg), defined_functions(pkg))
  )
}

# Files in a package's R directory run in the package namespace. Other files,
# including tests and vignettes of a package, use the packages they attach.
# A package's own and imported functions stay unqualified in all its files.
#
# Other files of the project and R's startup profiles may attach further
# packages before a script runs. These are `uncertain`: a call that only one of
# them exports is qualified with it, and a call that they could mask is left
# unchanged. Packages attached in the current session are `maskers`: they can
# only leave calls unchanged, so the session never decides a prefix.
file_context <- function(file, pkg_context = NULL, cache = new.env()) {
  path <- normalizePath(file, winslash = "/")
  if (!is.null(pkg_context) && dirname(path) == file.path(pkg_context$root, "R")) {
    return(pkg_context)
  }
  lines    <- readLines(file, warn = FALSE, encoding = "UTF-8")
  code     <- lapply(code_rows(lines, file), function(rows) lines[rows])
  attached <- attached_packages(code)
  known    <- c(attached, pkg_context$name, getOption("defaultPackages"), "base")

  root <- project_root(dirname(path))
  if (is.null(cache[[root]])) {
    assign(root, project_packages(root), envir = cache)
  }
  uncertain <- setdiff(unique(c(cache[[root]], profile_packages(path))), known)
  installed <- vapply(uncertain, function(p) nzchar(system.file(package = p)), logical(1))
  if (!all(installed)) {
    warning(
      file, ": can't check calls against packages that are attached elsewhere ",
      "but not installed: ", paste(uncertain[!installed], collapse = ", "),
      call. = FALSE
    )
  }
  uncertain <- uncertain[installed]

  list(
    use_packages     = unique(c(rev(attached), getOption("defaultPackages"), uncertain, "base")),
    ignore_functions = pkg_context$ignore_functions,
    attached         = attached,
    uncertain        = uncertain,
    maskers          = setdiff(loaded_packages(), known)
  )
}

# The nearest directory that marks a project, or `dir` itself. The home
# directory and the directories above it never count as a project.
project_root <- function(dir) {
  markers <- c(".git", "DESCRIPTION", ".here", "renv.lock", "_quarto.yml", "_bookdown.yml")
  home <- normalizePath("~", winslash = "/", mustWork = FALSE)
  d <- dir
  repeat {
    real <- normalizePath(d, winslash = "/", mustWork = FALSE)
    if (real == home || startsWith(home, paste0(sub("/$", "", real), "/"))) return(dir)
    if (any(file.exists(file.path(d, markers))) ||
        length(list.files(d, pattern = "[.]Rproj$")) > 0) {
      return(d)
    }
    parent <- dirname(d)
    if (parent == d) return(dir)
    d <- parent
  }
}

# Packages attached anywhere in the R, R Markdown and Quarto files of a project
project_packages <- function(root) {
  files <- list.files(
    root, pattern = "[.](R|Rmd|Rmarkdown|qmd)$", ignore.case = TRUE,
    recursive = TRUE, full.names = TRUE
  )
  libraries <- normalizePath(.libPaths(), winslash = "/", mustWork = FALSE)
  files <- files[!grepl("(^|/)(renv|packrat)/", files)]
  files <- files[!vapply(normalizePath(files, winslash = "/", mustWork = FALSE), function(f) {
    any(startsWith(f, paste0(libraries, "/")))
  }, logical(1))]
  unique(unlist(lapply(files, function(file) {
    lines <- read_lines_quietly(file)
    if (is.null(lines)) return(NULL)
    code <- lapply(code_rows(lines, file, strict = FALSE), function(rows) lines[rows])
    scan_attachments(code)$packages
  })))
}

# Packages that R's startup profiles attach or add to the default packages.
# R reads Rprofile.site and one user profile: R_PROFILE_USER, else .Rprofile
# in the working directory, else ~/.Rprofile. The working directory of a
# script is unknown, so the nearest .Rprofile above it counts. Files that a
# profile sources by a literal path are read too.
profile_packages <- function(path) {
  site <- Sys.getenv("R_PROFILE", file.path(R.home("etc"), "Rprofile.site"))
  user <- Sys.getenv("R_PROFILE_USER")
  if (!nzchar(user)) {
    dir <- dirname(path)
    repeat {
      if (file.exists(file.path(dir, ".Rprofile"))) {
        user <- file.path(dir, ".Rprofile")
        break
      }
      if (dirname(dir) == dir) {
        user <- path.expand("~/.Rprofile")
        break
      }
      dir <- dirname(dir)
    }
  }
  read_profile <- function(file, depth) {
    lines <- read_lines_quietly(file)
    if (is.null(lines) || depth > 3) return(NULL)
    found <- scan_attachments(list(lines))
    if (length(found$unclear) > 0) {
      warning(
        file, " calls ", paste(unique(found$unclear), collapse = ", "),
        ". Packages attached that way are not considered.", call. = FALSE
      )
    }
    # renv's activation script attaches no packages
    sources  <- found$sources[!grepl("renv/activate[.]R$", found$sources)]
    absolute <- grepl("^(/|~|[A-Za-z]:)", sources)
    sources[absolute]  <- path.expand(sources[absolute])
    sources[!absolute] <- file.path(dirname(file), sources[!absolute])
    c(found$packages, unlist(lapply(sources[file.exists(sources)], read_profile, depth = depth + 1)))
  }
  profiles <- c(site, user)
  unique(unlist(lapply(profiles[file.exists(profiles)], read_profile, depth = 0)))
}

# Packages attached by library(), require() and pacman::p_load() calls, in
# the order of the calls. Errors if the code attaches packages in ways that
# can't be followed statically.
attached_packages <- function(code) {
  found <- scan_attachments(code, strict = TRUE)
  # Sourced files may attach packages at any point of the script
  unclear <- c(if (length(found$sources) > 0) "source()", found$unclear)
  if (length(unclear) > 0) {
    stop(
      "Can't infer the attached packages because the file calls ",
      paste(unique(unclear), collapse = ", "), ". Pass `use_packages`.",
      call. = FALSE
    )
  }
  # Default packages are attached at startup, and library() does not move them
  setdiff(found$packages, c(getOption("defaultPackages"), "base"))
}

# Walk the calls in `code`, a list of character vectors. Returns the packages
# that library(), require(), pacman::p_load() and options(defaultPackages = )
# attach, the files that source() reads by a literal path, and the calls that
# attach packages in ways that can't be followed. Unless `strict`, code that
# doesn't parse is skipped.
scan_attachments <- function(code, strict = FALSE) {

  pkgs <- character()
  sources <- character()
  unclear <- character()

  walk <- function(x) {
    if (!is.call(x)) return()
    fun <- call_name(x)
    if (fun %in% c("library", "require")) {
      matched <- tryCatch(match.call(match.fun(fun), x), error = function(e) NULL)
      pkg <- matched$package
      if (!is.null(matched$character.only) && !isFALSE(matched$character.only)) {
        unclear <<- c(unclear, paste0(fun, "(character.only = )"))
      } else if (is.name(pkg) || is.character(pkg)) {
        pkgs <<- c(pkgs, as.character(pkg))
      } else if (!is.null(pkg)) {
        unclear <<- c(unclear, paste0(fun, "()"))
      }
    } else if (fun == "p_load") {
      args <- as.list(x)[-1]
      named <- names(args) %||% rep("", length(args))
      if (any(named %in% c("char", "character.only"))) {
        unclear <<- c(unclear, "p_load(char = )")
      }
      for (i in which(named == "")) {
        arg <- args[[i]]
        if (is.name(arg) || is.character(arg)) pkgs <<- c(pkgs, as.character(arg))
      }
    } else if (fun %in% c("source", "sys.source")) {
      if (length(x) > 1 && is.character(x[[2]])) {
        sources <<- c(sources, x[[2]])
      } else {
        unclear <<- c(unclear, paste0(fun, "()"))
      }
    } else if (fun %in% c("shelf", "pkg_attach", "pkg_attach2", "attachNamespace")) {
      unclear <<- c(unclear, paste0(fun, "()"))
    } else if (fun == "options" && "defaultPackages" %in% names(x)) {
      pkgs <<- c(pkgs, setdiff(string_literals(x$defaultPackages), "defaultPackages"))
    }
    args <- as.list(x)[-1]
    for (i in seq_along(args)) {
      # Skip empty arguments, as in x[, 1], before binding them to a variable
      if (identical(args[[i]], quote(expr = ))) next
      arg <- args[[i]]
      if (is.name(arg) && as.character(arg) %in% c("library", "require")) {
        # e.g. lapply(pkgs, library, character.only = TRUE)
        unclear <<- c(unclear, paste0(as.character(arg), " as an argument"))
      }
      walk(arg)
    }
  }

  for (piece in code) {
    # parse(text = NULL) would read standard input
    if (length(piece) == 0) next
    exprs <- if (strict) {
      parse(text = piece, keep.source = FALSE)
    } else {
      tryCatch(parse(text = piece, keep.source = FALSE), error = function(e) NULL)
    }
    for (expr in exprs) walk(expr)
  }

  list(packages = with_core_packages(pkgs), sources = unique(sources), unclear = unclear)

}

# Attaching tidyverse or tidymodels also attaches the packages in their `core`,
# after the package itself and in that order. Functions such as
# dplyr::filter() come from those, not from the package that is named.
with_core_packages <- function(pkgs) {
  unique(as.character(unlist(lapply(pkgs, function(pkg) {
    meta <- pkg %in% c("tidyverse", "tidymodels") && nzchar(system.file(package = pkg))
    c(pkg, if (meta) get0("core", envir = asNamespace(pkg), inherits = FALSE))
  }))))
}

# NULL for files that can't be read, such as broken links
read_lines_quietly <- function(file) {
  tryCatch(
    suppressWarnings(readLines(file, warn = FALSE, encoding = "UTF-8")),
    error = function(e) NULL
  )
}

string_literals <- function(x) {
  if (is.character(x)) return(x)
  if (is.call(x)) return(unlist(lapply(as.list(x)[-1], string_literals)))
  character()
}

# Name of the function a call calls, without `pkg::`. Calls of calls, such as
# `f()(x)`, give "".
call_name <- function(x) {
  fun <- x[[1]]
  if (is.call(fun) && is.name(fun[[1]]) && as.character(fun[[1]]) %in% c("::", ":::")) {
    fun <- fun[[3]]
  }
  if (is.name(fun)) as.character(fun) else ""
}

# Functions that a package defines at the top level of its R files
defined_functions <- function(pkg) {
  files <- list.files(file.path(pkg, "R"), pattern = "[.][Rr]$", full.names = TRUE)
  unlist(lapply(files, function(file) {
    exprs <- tryCatch(parse(file, keep.source = FALSE), error = function(e) NULL)
    vapply(exprs, function(x) {
      if (!is.call(x) || length(x) < 2) return(NA_character_)
      fun <- call_name(x)
      target <- if (fun %in% c("<-", "=", "<<-", "setGeneric")) x[[2]]
      if (is.name(target) || is.character(target)) as.character(target) else NA_character_
    }, character(1))
  }))
}

deparse_call <- function(x) {
  paste0("c(", paste0('"', x, '"', collapse = ", "), ")")
}

`%||%` <- function(x, y) if (is.null(x)) y else x
