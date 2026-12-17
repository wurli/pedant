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
  # Package contexts are shared by all files of a package
  pkg_contexts <- list()

  changed <- vapply(files, function(file) {
    tryCatch(
      {
        pkgs   <- use_packages
        ignore <- ignore_functions
        if (is.null(pkgs) || is.null(ignore)) {
          pkg <- package_root(file)
          if (!is.null(pkg)) {
            pkg_contexts[[pkg]] <<- pkg_contexts[[pkg]] %||% package_context(pkg)
          }
          context <- file_context(file, pkg_contexts[[pkg %||% ""]])
          pkgs    <- pkgs %||% context$use_packages
          ignore  <- ignore %||% context$ignore_functions
        }
        if (is.null(use_packages)) {
          inferred[file] <<- deparse_call(pkgs)
        }
        qualify_one_file(file, pkgs, ignore)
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

qualify_one_file <- function(file, use_packages, ignore_functions) {

  src   <- read_source(file)
  lines <- src$lines
  rows  <- unlist(code_rows(lines, file, warn = TRUE))

  if (length(rows) > 0) {
    # All chunks of a document are qualified together, so a function defined in
    # one chunk is known in the others
    lines[rows] <- qualify_calls(
      lines[rows], use_packages, ignore_functions, allow_partial = FALSE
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
code_rows <- function(lines, file, warn = FALSE) {
  if (!is_markdown(file)) {
    parse(text = lines, keep.source = FALSE)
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
    use_packages     = current_packages(pkg),
    ignore_functions = c(imported_functions(pkg), defined_functions(pkg))
  )
}

# Files in a package's R directory run in the package namespace. Other files,
# including tests and vignettes of a package, use the packages they attach.
# A package's own and imported functions stay unqualified in all its files.
file_context <- function(file, pkg_context = NULL) {
  dir <- dirname(normalizePath(file, winslash = "/"))
  if (!is.null(pkg_context) && dir == file.path(pkg_context$root, "R")) {
    return(pkg_context)
  }
  lines    <- readLines(file, warn = FALSE, encoding = "UTF-8")
  code     <- lapply(code_rows(lines, file), function(rows) lines[rows])
  attached <- attached_packages(code)
  list(
    use_packages     = unique(c(rev(attached), getOption("defaultPackages"), "base")),
    ignore_functions = pkg_context$ignore_functions
  )
}

# Packages attached by library(), require() and pacman::p_load() calls, in
# the order of the calls. Errors if the code attaches packages in ways that
# can't be followed statically.
attached_packages <- function(code) {

  pkgs <- character()
  unclear <- character()

  walk <- function(x) {
    if (!is.call(x)) return()
    fun <- call_name(x)
    if (fun %in% c("library", "require")) {
      matched <- match.call(match.fun(fun), x)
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
      for (arg in args[named == ""]) {
        if (is.name(arg) || is.character(arg)) pkgs <<- c(pkgs, as.character(arg))
      }
    } else if (fun %in% c("source", "sys.source", "shelf", "pkg_attach", "pkg_attach2", "attachNamespace")) {
      unclear <<- c(unclear, paste0(fun, "()"))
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
    for (expr in parse(text = piece, keep.source = FALSE)) walk(expr)
  }

  if (length(unclear) > 0) {
    stop(
      "Can't infer the attached packages because the file calls ",
      paste(unique(unclear), collapse = ", "), ". Pass `use_packages`.",
      call. = FALSE
    )
  }

  # Default packages are attached at startup, and library() does not move them
  setdiff(unique(pkgs), c(getOption("defaultPackages"), "base"))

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
