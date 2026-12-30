# Where the cursor is, in terms of R's code.

#' The context of a completion
#'
#' @description
#' What methods of [complete_argument()] know about where the cursor is. It is
#' a list with:
#'
#' * `arg`: the argument being written, a string: the name of a formal
#'   argument, or the name the user gave to one that goes to `...`. It is
#'   `"..."` for a value without a name that goes there. For `f(x, tr`, it is the
#'   second argument, by position.
#' * `naming`: whether what is written may be the name of an argument, as in
#'   `f(x, tr`, rather than a value, as in `f(x, y = tr` and `f(x, "tr`.
#' * `in_string`: whether the cursor is in a string.
#' * `token`: what is written so far, `"tr"` here. Completions don't have to
#'   take it into account: those that don't match are dropped.
#' * `fun`, `package`: the function called, and its package, `""` for a function
#'   of the user.
#' * `call`: the call, as code. The argument being written is
#'   `.__cursor__.`.
#' * `env`: the environment where the code will run.
#'
#' `context_value()` gives the value of another argument of the call, if it
#' is known without running code: a variable, an element of one, or a constant.
#'
#' @param context A context, as given to methods of [complete_argument()].
#' @param arg The name of an argument, a string.
#' @returns `context_value()` returns the value, or `NULL` when it isn't
#'   known.
#' @export
#' @examples
#' register_completion("read_sheet", function(context) {
#'   if (context$arg == "sheet") {
#'     book <- context_value(context, "book")
#'     items_values(context, names(book))
#'   }
#' })
#'
#' read_sheet <- function(book, sheet) book[[sheet]]
#' book <- list(first = 1, second = 2)
#' complete_code("read_sheet(book, ")
context_value <- function(context, arg) {
  expr <- context$args[[arg]]
  if (is.null(expr)) {
    return(NULL)
  }
  value <- known_value(expr, context)
  if (is_unknown(value)) NULL else value
}

new_context <- function(code, cursor, env = globalenv()) {
  code <- enc2utf8(code)
  cursor <- max(0L, min(as.integer(cursor), nchar(code)))
  at <- cursor_at(code, cursor)

  context <- list(
    token = at$token,
    start = at$start,
    cursor = cursor,
    in_string = at$quote %in% c("\"", "'"),
    quote = at$quote,
    comment = at$comment,
    number = at$number,
    # An argument that already has its `=`.
    has_equal = grepl("^\\s*=(?!=)", at$after, perl = TRUE),
    env = env,
    path = list(),
    before = list(),
    parsed = FALSE
  )
  if (at$comment || at$number) {
    return(context)
  }

  exprs <- parse_at(at)
  if (is.null(exprs)) {
    return(context)
  }
  exprs <- lapply(exprs, expand_pipes)
  for (i in seq_along(exprs)) {
    path <- find_path(exprs[[i]])
    if (!is.null(path)) {
      context$path <- path
      context$before <- exprs[seq_len(i - 1L)]
      context$parsed <- TRUE
      break
    }
  }
  context$before <- c(context$before, statements_before(context$path))
  context$calls <- context_calls(context)
  context
}

# The statements before the cursor in the blocks that it is in.
statements_before <- function(path) {
  blocks <- Filter(\(node) call_name(node$call) == "{", path)
  unlist(lapply(blocks, function(node) {
    as.list(node$call)[seq_len(node$index - 1L)][-1L]
  }))
}

# The calls that what is written is an argument of, from the innermost, each
# as call_context() gives it. Operators, and c(), are on the way: in f(a == b),
# b is in an argument of f(). Blocks and functions aren't: they have their own
# code.
context_calls <- function(context) {
  calls <- list()
  direct <- TRUE
  for (node in rev(context$path)) {
    name <- call_name(node$call)
    # The arguments of a function, where it is defined, aren't a call either.
    if (name %in% c("{", "function") || !is.call(node$call)) {
      break
    }
    if (is_operator(node$call)) {
      direct <- FALSE
      next
    }
    # What is written is the function.
    if (node$index == 1L) {
      direct <- FALSE
      next
    }
    calls <- c(calls, list(call_context(node, context, direct)))
    if (name != "c") {
      break
    }
    direct <- FALSE
  }
  calls
}

call_context <- function(node, context, direct) {
  call <- node$call
  functions <- called_functions(call, context)
  first <- if (length(functions)) functions[[1L]]

  given_name <- names(call)[node$index] %||% ""
  naming <- direct &&
    !nzchar(context$quote) &&
    (node$named || !nzchar(given_name))

  # The argument that has the cursor, whole, is the placeholder.
  marked <- call
  marked[[node$index]] <- placeholder_symbol
  if (node$named) {
    names(marked)[node$index] <- ""
  }
  args <- as.list(marked)[-1L]
  arg <- given_name
  if (length(functions)) {
    last <- functions[[length(functions)]]
    matched <- match_arguments(last$fn, marked)
    args <- matched$args
    arg <- matched$arg
  }
  if (node$named) {
    arg <- "..."
  }

  list(
    call = marked,
    index = node$index,
    functions = functions,
    fun = first$name %||% call_function_name(call),
    package = first$package %||% "",
    arg = arg,
    args = args[!vapply(args, is_placeholder, NA)],
    naming = naming
  )
}

# The arguments of a call by the names of the formals, and which one is the
# placeholder: "..." for one without a name that goes to the dots.
match_arguments <- function(fn, call) {
  definition <- if (is.primitive(fn)) args(fn) else fn
  matched <- if (is.function(definition)) {
    tryCatch(
      match.call(definition, call, envir = emptyenv()),
      error = function(e) NULL
    )
  }
  # An argument that is one too many, or has a name that isn't complete yet.
  args <- as.list(matched %||% call)[-1L]
  names <- names(args) %||% rep("", length(args))
  names(args) <- names
  position <- which(vapply(args, is_placeholder, NA))[1L]
  arg <- if (is.na(position)) "" else names[[position]]
  if (!nzchar(arg)) {
    arg <- "..."
  }
  list(args = args, arg = arg)
}

# The values of the arguments that are functions, for dots that go to them.
supplied_functions <- function(call, context) {
  names <- names(call$args)
  names <- names[nzchar(names)]
  values <- list()
  names_of <- list()
  for (name in intersect(names, function_arguments)) {
    expr <- call$args[[name]]
    value <- known_function(expr, context)
    if (!is_unknown(value)) {
      values[[name]] <- value
      names_of[[name]] <- call_or_symbol_name(expr)
    }
  }
  structure(values, names_of = names_of)
}

call_or_symbol_name <- function(expr) {
  if (is.symbol(expr) || is.character(expr)) {
    return(as.character(expr))
  }
  if (call_name(expr) %in% c("::", ":::")) as.character(expr[[3L]]) else ""
}

# The arguments of a call that aren't given yet.
call_arguments <- function(call, context) {
  if (!length(call$functions)) {
    return(arguments_table(list(new_function(function() NULL))))
  }
  table <- arguments_table(
    call$functions,
    supplied_functions(call, context),
    dispatch_class(call$call, context)
  )
  given <- setdiff(names(call$args), "")
  keep <- !table$name %in% given
  functions <- attr(table, "functions")
  table <- table[keep, ]
  attr(table, "functions") <- functions
  table
}
