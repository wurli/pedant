#' Make function calls explicit
#'
#' This function takes a block of code and seeks to make all function calls
#' 'explicit' through the use of the double-colon operator `::`. This function
#' is bound to the RStudio addin `"Make function calls explicit"`. See examples
#' for usage.
#'
#' This function behaves differently depending on the context.
#' - **Not package development**: If the current
#' context is not package development, then it will make function calls explicit
#' using the currently attached packages (i.e. the ones attached by calls to
#' `library()`).
#' - **Package development**: If it detects that the current context is package
#' development it will make function calls explicit using packages in the
#' 'Imports' field of the package `DESCRIPTION`. If the package being developed
#' imports any packages in their entirety (i.e. if `import(pkg)` appears in the
#' `NAMESPACE` file), calls to functions from these packages will be left
#' unchanged.
#' See `current_packages()` for more information.
#'
#' Function calls are found with R's own parser. Strings, comments,
#' `pkg::fun()`, `obj$fun()` and `obj@fun()` are left unchanged. So are calls
#' to names that the code assigns or receives as function arguments, within
#' the scope of the assignment or function. Incomplete code, such as a
#' selection that ends with a pipe or starts with `} else {`, is qualified from
#' its tokens alone.
#'
#' Calls inside model formulas, such as `y ~ s(x) + offset(z)`, are left
#' unchanged, because modelling functions recognise terms like `offset()` and
#' `s()` by name. One-sided formulas that use the pronouns `.x`, `.y` or `..1`,
#' as in `purrr::map(x, ~ f(.x))`, are function bodies and are qualified.
#'
#' @param code Code to transform. Either a character vector or `NULL`, in which
#'   case any highlighted code (in RStudio) will be used.
#' @param use_packages A character vector of package names. The order is
#'   important here - see examples for details.
#' @param ignore_functions Functions to ignore when applying the transformation
#'
#' @return The transformed `code`, with the same length as `code`
#' @seealso [qualify_file()], [qualify_dir()] and [qualify_pkg()] to transform
#'   files in place.
#' @export
#'
#' @examples
#' code <- "
#'   cars <- as_tibble(mtcars)
#'   cars %>%
#'     filter(mpg > 20) %>%
#'     summarise(across(everything(), n_distinct))
#' "
#'
#' # Code will be transformed to use the double-colon operator, but notice
#' # that `n_distinct` is not transformed as it is not followed by `()`
#' cat(add_double_colons(code, "dplyr"))
#'
#' # You can specify functions that shouldn't be transformed:
#' cat(add_double_colons(code, "dplyr", ignore_functions = "across"))
#'
#' # Beware namespace conflicts! The following are not the same, mimicking
#' # the effects of reordering calls to `library()`:
#' cat(add_double_colons(code, c("dplyr", "stats")))
#'
#' cat(add_double_colons(code, c("stats", "dplyr")))
add_double_colons <- function(code = NULL,
                              use_packages = current_packages(),
                              ignore_functions = imported_functions()) {

  # Error trapping + check if we're replacing highlighted code
  if (is.null(code)) {
    if (!requireNamespace("rstudioapi", quietly = TRUE)) {
      stop("{rstudioapi} must be installed")
    }
    if (!rstudioapi::isAvailable()) {
      stop("RStudio is not available")
    }
    replace_selection <- TRUE
    code <- rstudioapi::selectionGet()$value
  } else {
    replace_selection <- FALSE
  }

  out <- qualify_calls(code, use_packages, ignore_functions)

  if (replace_selection) {
    rstudioapi::insertText(out)
    return(invisible(out))
  }

  out

}

# `attached` are packages that the code attaches itself. `uncertain` are
# packages that may or may not be attached when the code runs, and `maskers`
# are packages that may mask others but are never used to qualify a call. A
# call that resolves to another package, but that an uncertain package or a
# masker also exports, is left unchanged, because its meaning depends on how
# the code is run. So is a call to an uncertain package that base also
# exports.
qualify_calls <- function(code, use_packages, ignore_functions,
                          allow_partial = TRUE, attached = NULL,
                          uncertain = NULL, maskers = NULL) {

  if (!is.character(code) || anyNA(code)) {
    stop("`code` must be a character vector without missing values", call. = FALSE)
  }

  if (length(code) == 0) {
    return(code)
  }

  # Elements may contain several lines; the parser counts lines across them
  n_lines <- lengths(gregexpr("\n", code, fixed = TRUE)) + 1L
  n_lines[!grepl("\n", code, fixed = TRUE)] <- 1L
  lines <- if (all(n_lines == 1L)) code else unlist(lapply(code, split_lines), use.names = FALSE)
  # Keep the carriage returns of CRLF line endings away from the parser
  cr <- endsWith(lines, "\r")
  lines[cr] <- substr(lines[cr], 1, nchar(lines[cr]) - 1)

  parsed <- parse_lines(lines, allow_partial)
  calls  <- find_calls(parsed$pd, parsed$complete, length(lines))
  funs   <- strip_quotes(calls$text)

  # Names that the code binds refer to those bindings
  skip <- funs %in% ignore_functions |
    in_model_formula(parsed$pd, calls, parsed$complete) |
    if (parsed$complete) {
      bound_in_scope(parsed$pd, calls, funs)
    } else {
      funs %in% bound_anywhere(parsed$pd)
    }

  pkg_lookup <- lapply(use_packages, getNamespaceExports)
  find_pkg <- function(fun) {
    for (i in seq_along(use_packages)) {
      if (fun %in% pkg_lookup[[i]]) return(use_packages[i])
    }
    NA_character_
  }
  unique_funs <- unique(funs)
  pkgs <- vapply(unique_funs, find_pkg, character(1))[match(funs, unique_funs)]

  no_pkg <- is.na(pkgs) & !skip
  if (any(no_pkg)) {
    missing <- unique(calls$text[no_pkg])
    warning(sprintf(
      "Couldn't find packages exporting %d function(s): `%s()`",
      length(missing), paste(missing, collapse = "()`, `")
    ), call. = FALSE)
  }

  ambiguous <- logical(length(funs))
  others <- c(uncertain, setdiff(maskers, uncertain))
  if (length(others) > 0) {
    other_exports <- lapply(others, function(pkg) {
      suppressWarnings(suppressMessages(getNamespaceExports(pkg)))
    })
    base_exports <- getNamespaceExports("base")
    rivals <- lapply(seq_along(funs), function(i) {
      if (skip[i] || is.na(pkgs[i]) || pkgs[i] %in% c("base", attached)) return(character())
      exports <- vapply(other_exports, function(e) funs[i] %in% e, logical(1))
      rivals <- setdiff(others[exports], pkgs[i])
      if (pkgs[i] %in% uncertain && funs[i] %in% base_exports) c(rivals, "base") else rivals
    })
    ambiguous <- lengths(rivals) > 0
    if (any(ambiguous)) {
      first <- !duplicated(funs) & ambiguous
      warning(sprintf(
        "Left %d call(s) unchanged because their package depends on how the code is run: %s. Pass `use_packages` to choose.",
        sum(ambiguous),
        paste0(
          "`", calls$text[first], "()` (",
          vapply(which(first), function(i) paste(c(pkgs[i], rivals[[i]]), collapse = " or "), character(1)),
          ")", collapse = ", "
        )
      ), call. = FALSE)
    }
  }

  qualify <- !skip & !ambiguous & !is.na(pkgs) & pkgs != "base"
  lines   <- insert_prefixes(
    lines, calls$line1[qualify], calls$col1[qualify], paste0(pkgs[qualify], "::")
  )

  if (inherits(try(parse_lines(lines, allow_partial), silent = TRUE), "try-error")) {
    stop("Qualifying the calls produced invalid R code. Please report this as a bug.", call. = FALSE)
  }

  lines[cr] <- paste0(lines[cr], "\r")

  # Map the lines back onto the elements of `code`
  out <- if (all(n_lines == 1L)) {
    lines
  } else {
    vapply(
      split(lines, rep(seq_along(code), n_lines)),
      paste, character(1), collapse = "\n", USE.NAMES = FALSE
    )
  }
  names(out) <- names(code)
  out

}

# Parse `lines` and return their parse data. With `allow_partial`, code that
# R cannot parse, such as a selection that ends with a pipe or starts with
# `} else {`, is accepted once its tokens cover all of it. Brackets, commas,
# `else` and binary operators that the parser rejects are blanked out first.
# The parse data of such code has no complete syntax tree.
parse_lines <- function(lines, allow_partial = FALSE) {
  attempt <- parse_attempt(lines)
  if (attempt$complete || !allow_partial) {
    if (!attempt$complete) stop("Can't parse `code`: ", attempt$error, call. = FALSE)
    return(attempt)
  }
  error <- attempt$error
  for (i in seq_len(100)) {
    if (attempt$covered) {
      attempt$complete <- FALSE
      return(attempt)
    }
    term <- attempt$pd[attempt$pd$terminal, ]
    bad  <- term[order(term$line1, term$col1, decreasing = TRUE)[1], ]
    if (nrow(term) == 0 || !bad$token %in% blankable_tokens) break
    lines   <- blank_token(lines, bad)
    attempt <- parse_attempt(lines)
    attempt$covered <- attempt$covered || attempt$complete
  }
  stop("Can't parse `code`: ", error, call. = FALSE)
}

blankable_tokens <- c(
  "'}'", "')'", "']'", "','", "ELSE", "SPECIAL", "PIPE", "PIPEBIND",
  "'+'", "'-'", "'*'", "'/'", "'^'", "'~'", "'?'", "':'", "AND", "AND2",
  "OR", "OR2", "EQ", "NE", "GT", "GE", "LT", "LE", "LEFT_ASSIGN",
  "EQ_ASSIGN", "RIGHT_ASSIGN"
)

blank_token <- function(lines, token) {
  x <- lines[token$line1]
  cols <- parser_cols(x)
  from <- match(token$col1, cols)
  to   <- match(token$col2, cols)
  substr(x, from, to) <- strrep(" ", to - from + 1)
  lines[token$line1] <- x
  lines
}

parse_attempt <- function(lines) {
  op <- options(keep.parse.data = TRUE)
  on.exit(options(op))
  srcfile <- srcfilecopy("<code>", lines)
  error <- tryCatch(
    {
      parse(text = lines, keep.source = TRUE, srcfile = srcfile)
      NULL
    },
    error = conditionMessage
  )
  pd <- utils::getParseData(srcfile)
  if (is.null(pd)) {
    # Code without tokens, e.g. "" or only whitespace
    pd <- data.frame(
      line1 = integer(), col1 = integer(), line2 = integer(), col2 = integer(),
      id = integer(), parent = integer(), token = character(),
      terminal = logical(), text = character()
    )
  }
  list(pd = pd, complete = is.null(error), covered = covers(pd, lines), error = error)
}

# Whether the tokens reach the last non-blank character of `lines`
covers <- function(pd, lines) {
  content <- which(grepl("\\S", lines))
  if (length(content) == 0) {
    return(TRUE)
  }
  last <- content[length(content)]
  end  <- parser_cols(lines[last])[regexpr("\\S\\s*$", lines[last])]
  any(pd$terminal & pd$line2 == last & pd$col2 == end)
}

# Names followed by `(`, except after `::`, `:::`, `$` and `@`. If the parse is
# incomplete, the parser may not have marked a call's name, so plain symbols
# followed by `(` on the same line count too.
find_calls <- function(pd, complete, n_lines) {
  term <- pd[pd$terminal & pd$token != "COMMENT", ]
  term <- term[order(term$line1, term$col1), ]
  n <- nrow(term)
  if (n == 0) {
    return(term)
  }
  next_token <- c(term$token[-1], "")
  same_line  <- c(term$line1[-1] == term$line2[-n], FALSE)
  prev_token <- c("", term$token[-n])
  is_call <- term$token == "SYMBOL_FUNCTION_CALL" |
    (!complete & term$token == "SYMBOL" & next_token == "'('" & same_line)
  is_call <- is_call &
    !prev_token %in% c("NS_GET", "NS_GET_INT", "'$'", "'@'") &
    term$line1 >= 1 & term$line1 <= n_lines
  term[is_call, ]
}

split_lines <- function(x) {
  regmatches(x, gregexpr("\n", x, fixed = TRUE), invert = TRUE)[[1]]
}

strip_quotes <- function(x) {
  sub("^([`'\"])(.*)\\1$", "\\2", x)
}

# Whether each call refers to a name that the code binds itself: an argument
# of an enclosing function, or a name assigned in an enclosing function or at
# the top level. `<<-` assigns outside the function, so it counts everywhere.
bound_in_scope <- function(pd, calls, funs) {

  row_of <- integer(max(pd$id, 0))
  row_of[pd$id] <- seq_len(nrow(pd))
  parent_of <- function(id) pd$parent[row_of[id]]
  is_definition <- pd$id %in%
    pd$parent[pd$token == "FUNCTION" | (pd$terminal & pd$text == "\\")]
  enclosing_definition <- function(id) {
    repeat {
      id <- parent_of(id)
      if (id == 0 || is_definition[row_of[id]]) return(id)
    }
  }

  bound <- new.env(hash = TRUE, parent = emptyenv())
  bind <- function(scope, name) {
    scope <- as.character(scope)
    assign(scope, c(bound[[scope]], name), envir = bound)
  }

  for (i in which(pd$token == "SYMBOL_FORMALS")) {
    bind(pd$parent[i], pd$text[i])
  }

  # Rows of the children of each expression, indexed by the expression's id
  children <- vector("list", length(row_of))
  by_parent <- split(seq_len(nrow(pd)), pd$parent)
  parents <- as.integer(names(by_parent))
  children[parents[parents > 0]] <- by_parent[parents > 0]

  for (i in which(is_assignment(pd))) {
    operands <- children[[pd$parent[i]]]
    operands <- operands[pd$token[operands] == "expr"]
    if (pd$token[i] == "RIGHT_ASSIGN") operands <- rev(operands)
    target <- children[[pd$id[operands[1]]]]
    if (length(target) == 1 && pd$token[target] %in% c("SYMBOL", "STR_CONST")) {
      scope <- if (pd$text[i] %in% c("<<-", "->>")) 0 else enclosing_definition(pd$parent[i])
      bind(scope, strip_quotes(pd$text[target]))
    }
  }

  vapply(seq_len(nrow(calls)), function(i) {
    id <- calls$parent[i]
    repeat {
      if (id == 0 || is_definition[row_of[id]]) {
        if (funs[i] %in% bound[[as.character(id)]]) return(TRUE)
        if (id == 0) return(FALSE)
      }
      id <- parent_of(id)
    }
  }, logical(1))

}

# Without a syntax tree, every argument and assigned name counts everywhere
bound_anywhere <- function(pd) {
  term <- pd[pd$terminal & pd$token != "COMMENT", ]
  term <- term[order(term$line1, term$col1), ]
  n <- nrow(term)
  if (n == 0) {
    return(character())
  }
  op <- is_assignment(term)
  rightward <- term$text %in% c("->", "->>")
  targets <- term$token %in% c("SYMBOL", "STR_CONST") & (
    c(op[-1] & !rightward[-1], FALSE) | c(FALSE, op[-n] & rightward[-n])
  )
  strip_quotes(c(term$text[term$token == "SYMBOL_FORMALS"], term$text[targets]))
}

is_assignment <- function(pd) {
  pd$token %in% c("LEFT_ASSIGN", "EQ_ASSIGN", "RIGHT_ASSIGN") & pd$text != ":="
}

# Whether each call is inside a model formula, such as `y ~ s(x) + offset(z)`.
# Modelling functions recognise terms like offset() and s() by name, so a
# qualified call can change or break the model. One-sided formulas that use
# the lambda pronouns .x, .y or ..1, as in purrr::map(x, ~ f(.x)), are function
# bodies and do not count.
in_model_formula <- function(pd, calls, complete) {

  if (nrow(calls) == 0 || !any(pd$token == "'~'")) {
    return(logical(nrow(calls)))
  }
  if (!complete) {
    return(in_formula_tokens(pd, calls))
  }

  row_of <- integer(max(pd$id))
  row_of[pd$id] <- seq_len(nrow(pd))
  tilde <- which(pd$token == "'~'")
  formula_rows <- row_of[pd$parent[tilde]]
  is_formula <- logical(nrow(pd))
  is_formula[formula_rows] <- TRUE

  nearest_formula <- function(id) {
    while (id != 0 && !is_formula[row_of[id]]) id <- pd$parent[row_of[id]]
    id
  }

  # A pronoun marks every formula around it, so `~ lm(y ~ s(.x))` is a lambda
  is_lambda <- logical(nrow(pd))
  for (i in which(pd$token == "SYMBOL" & is_pronoun(pd$text))) {
    f <- nearest_formula(pd$parent[i])
    while (f != 0) {
      is_lambda[row_of[f]] <- TRUE
      f <- nearest_formula(pd$parent[row_of[f]])
    }
  }
  # A one-sided formula starts with its tilde
  one_sided <- pd$line1[tilde] == pd$line1[formula_rows] &
    pd$col1[tilde] == pd$col1[formula_rows]
  is_lambda[formula_rows] <- is_lambda[formula_rows] & one_sided

  vapply(calls$parent, function(id) {
    f <- nearest_formula(id)
    f != 0 && !is_lambda[row_of[f]]
  }, logical(1))

}

# Without a syntax tree, a formula runs from its tilde to the next comma or
# closing bracket at the same depth. At the top level it also ends at a line
# break that does not follow an operator.
in_formula_tokens <- function(pd, calls) {
  term <- pd[pd$terminal & pd$token != "COMMENT", ]
  term <- term[order(term$line1, term$col1), ]
  n <- nrow(term)
  closes <- term$token %in% c("')'", "']'", "'}'")
  change <- term$token %in% c("'('", "'['", "'{'") + 2 * (term$token == "LBB") - closes
  depth  <- cumsum(c(0, change[-n]))
  starts <- c("'('", "','", "EQ_SUB", "EQ_ASSIGN", "LEFT_ASSIGN", "'{'", "';'")

  masked <- logical(n)
  for (i in which(term$token == "'~'")) {
    d <- depth[i]
    j <- i + 1
    while (j <= n && depth[j] >= d &&
           !(depth[j] == d && (closes[j] || term$token[j] %in% c("','", "';'"))) &&
           !(d == 0 && term$line1[j] > term$line2[j - 1] &&
               !term$token[j - 1] %in% continuing_tokens)) {
      j <- j + 1
    }
    span <- seq_len(j - i - 1) + i
    lambda <- (i == 1 || term$token[i - 1] %in% starts) &&
      any(term$token[span] == "SYMBOL" & is_pronoun(term$text[span]))
    if (!lambda) masked[span] <- TRUE
  }

  masked[match(paste(calls$line1, calls$col1), paste(term$line1, term$col1))]
}

is_pronoun <- function(x) grepl("^([.][xy]|[.][.][0-9]+)$", x)

# Tokens after which an expression continues on the next line
continuing_tokens <- c(
  "'~'", "SPECIAL", "PIPE", "'+'", "'-'", "'*'", "'/'", "'^'", "AND", "AND2",
  "OR", "OR2", "EQ", "NE", "GT", "GE", "LT", "LE", "LEFT_ASSIGN", "EQ_ASSIGN",
  "RIGHT_ASSIGN", "'?'", "':'", "'!'"
)

# Parser column of each character. The parser expands tabs to the next
# multiple of 8 when it counts columns.
parser_cols <- function(line) {
  chars <- strsplit(line, "", fixed = TRUE)[[1]]
  if (!"\t" %in% chars) {
    return(seq_along(chars))
  }
  cols <- integer(length(chars))
  pos  <- 1L
  for (i in seq_along(chars)) {
    cols[i] <- pos
    pos <- if (chars[i] == "\t") (pos - 1L) %/% 8L * 8L + 9L else pos + 1L
  }
  cols
}

insert_prefixes <- function(lines, line, col, prefix) {
  # Work from the end of each line so earlier positions stay valid
  for (i in order(line, col, decreasing = TRUE)) {
    x     <- lines[line[i]]
    start <- match(col[i], parser_cols(x))
    lines[line[i]] <- paste0(
      substr(x, 1, start - 1), prefix[i], substr(x, start, nchar(x))
    )
  }
  lines
}
