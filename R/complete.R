#' Complete code, or inspect it
#'
#' @description
#' What the kernel does when the user presses Tab, or Shift + Tab, in a
#' notebook: `complete_code()` gives the completions of code, and
#' `inspect_code()` what to show about what is at the cursor. They work without a
#' kernel, to try methods of [complete_argument()], and to test them.
#'
#' The code isn't run: variables are looked up in `env`, and no function of the
#' code is called.
#'
#' @param code Code, a string, finished or not.
#' @param cursor The number of characters before the cursor, at the end by
#'   default.
#' @param env The environment where the code would run.
#'
#' @returns `complete_code()` returns a data frame of class
#'   `completion_items`, with a row for each completion:
#'   * `text`: what is inserted.
#'   * `type`: what it is.
#'   * `doc`: its description, when a method of [complete_argument()] gives one.
#'
#'   `inspect_code()` returns what is shown, text, or `NULL`.
#' @export
#' @examples
#' complete_code("lm(mpg ~ cyl, data = mtcars, we")
#' complete_code("mtcars |> subset(cy")
#' inspect_code("plot(mtcars, main = ")
complete_code <- function(code, cursor = nchar(code), env = globalenv()) {
  complete_context(new_context(code, cursor, env))
}

complete_context <- function(context) {
  items <- find_items(context)
  # What is inserted starts at the token: a quote, or a backtick, isn't a
  # difference.
  bare <- sub("^[`\"']", "", items$text)
  if (nzchar(context$quote)) {
    if (context$quote == "`") {
      items$text <- sub("^`(.*)`( = )?$", "\\1", items$text)
    }
    bare <- items$text
  }
  exact <- starts_with(bare, context$token)
  within <- !exact &
    nchar(context$token) > 1L &
    grepl(tolower(context$token), tolower(bare), fixed = TRUE) &
    grepl("^(argument|column|method|field|active|value)", items$type)
  # Those with the same case first, in each kind.
  same_case <- startsWith(bare, context$token)
  kind <- match(items$type, unique(items$type))
  first <- which(exact)
  first <- first[order(kind[first], !same_case[first])]
  items <- rbind(items[first, ], items[within, ])
  items <- items[!duplicated(items$text), ]
  rownames(items) <- NULL
  items
}

find_items <- function(context) {
  if (context$comment || context$number || !context$parsed) {
    return(no_items())
  }

  node <- if (length(context$path)) context$path[[length(context$path)]]
  # The user is naming an argument of a new function.
  if (isTRUE(node$named) && !is.call(node$call)) {
    return(no_items())
  }
  extracted <- extractor_items(node, context)
  if (!is.null(extracted)) {
    return(extracted)
  }

  call <- if (length(context$calls)) context$calls[[1L]]
  if (context$in_string) {
    return(string_items(context, call))
  }

  arguments <- no_items()
  values <- NULL
  if (!is.null(call)) {
    if (call$naming) {
      arguments <- named_items(context, call)
      # What has an equal sign can only be the name of an argument.
      if (node$named) {
        return(arguments)
      }
    }
    values <- value_items(context, call)
    if (!is.null(values) && !identical(call$arg, "...")) {
      return(rbind(values, arguments))
    }
  }
  rbind(
    arguments,
    values,
    items_columns(context),
    comparison_items(context),
    object_items(context)
  )
}

# After `$`, `@`, `::`, or in `[[`.
extractor_items <- function(node, context) {
  operator <- call_name(node$call)
  if (is.null(node) || node$named || !operator %in% extractors) {
    return(NULL)
  }

  if (operator %in% c("::", ":::")) {
    if (node$index == 2L) {
      return(NULL)
    }
    return(package_items(
      as.character(node$call[[2L]]),
      internal = operator == ":::"
    ))
  }
  if (operator %in% c("$", "@")) {
    if (node$index != 3L) {
      return(NULL)
    }
    items <- member_items(node$call[[2L]], context, slot = operator == "@")
    items$text <- backquote(items$text)
    return(items)
  }

  if (node$index < 3L) {
    return(NULL)
  }
  if (operator == "[" && !context$in_string) {
    return(NULL)
  }
  shape <- shape_of(node$call[[2L]], context)
  names <- shape$columns
  if (is.null(names) && is.environment(shape$value)) {
    names <- ls(shape$value)
  }
  if (is.null(names) && operator == "[") {
    names <- names(shape$value)
  }
  type <- if (is.data.frame(shape$value)) "column" else "element"
  items <- items_values(context, names, type)
  if (context$in_string) items else rbind(items, object_items(context))
}

extractors <- c("::", ":::", "$", "@", "[[", "[")

member_items <- function(expr, context, slot = FALSE) {
  shape <- shape_of(expr, context)
  if (is.null(shape)) {
    return(no_items())
  }
  if (slot) {
    if (is.null(shape$value)) {
      return(no_items())
    }
    kind <- if (isS4(shape$value)) "slot" else "property"
    return(completion_items(slot_names(shape$value), kind))
  }
  if (!is.null(shape$r6)) {
    return(r6_items(shape$r6))
  }
  if (is.null(shape$value)) {
    return(completion_items(shape$columns, shape$type %||% "column"))
  }
  tryCatch(
    check_items(complete_members(shape$value)) %||% no_items(),
    error = function(e) {
      log_failure("complete_members()", e)
      completion_items(shape$columns, "element")
    }
  )
}

package_items <- function(package, internal = FALSE) {
  tryCatch(
    {
      ns <- asNamespace(package)
      names <- if (internal) ls(ns, all.names = TRUE) else exported_names(ns)
      names <- sort(names[!grepl("^\\.__", names)])
      data <- if (internal) character() else data_names(ns)
      completion_items(
        backquote(c(names, data)),
        rep(c("function", "dataset"), c(length(names), length(data)))
      )
    },
    error = function(e) no_items()
  )
}

exported_names <- function(ns) {
  if (isBaseNamespace(ns)) ls(ns, all.names = TRUE) else getNamespaceExports(ns)
}

data_names <- function(ns) {
  if (isBaseNamespace(ns)) {
    return(character())
  }
  data <- getNamespaceInfo(ns, "lazydata")
  if (is.environment(data)) ls(data) else character()
}

# In a string: what the function says, the choices of the argument, the values
# it is compared to, and otherwise files.
string_items <- function(context, call) {
  for (enclosing in context$calls) {
    items <- value_items(context, enclosing)
    if (!is.null(items)) {
      return(items)
    }
  }
  compared <- comparison_items(context)
  if (nrow(compared)) {
    return(compared)
  }
  # In verbs that take the names of columns.
  columns <- items_columns(context)
  rbind(columns, items_files(context))
}

# The names of the arguments of a call.
named_items <- function(context, call) {
  context$naming <- TRUE
  table <- call_arguments(call, context)
  items <- argument_items(context, table)

  # The names that a method gives for `...`, even when the value at this
  # position would go to another argument: geom_point(aes(x, y), size = 2).
  functions <- c(attr(table, "functions"), rev(call$functions))
  has_dots <- vapply(
    functions,
    \(fn) "..." %in% names(function_formals(fn$fn)),
    NA
  )
  if (any(has_dots) && call$arg != "...") {
    call$arg <- "..."
    dots <- ask_argument(context, call, functions[has_dots])
    if (!is.null(dots)) {
      is_name <- grepl(if (context$has_equal) "" else " = $", dots$text)
      items <- rbind(items, dots[is_name, ])
    }
  }
  items
}

# What a value of the argument can be, or NULL when it can be anything.
value_items <- function(context, call) {
  owner <- argument_owner(call, context)
  functions <- call$functions
  if (!is.null(owner$fn)) {
    functions <- c(functions, list(owner$fn))
  }
  # What goes to the dots goes to where they go.
  if (call$arg == "...") {
    table <- call_arguments(call, context)
    functions <- c(attr(table, "functions"), rev(functions))
  }

  items <- ask_argument(context, call, functions)
  if (!is.null(items)) {
    return(items)
  }
  choices <- argument_choices(owner$default, owner$fn$fn)
  if (is.character(choices)) {
    return(items_values(context, choices))
  }
  if (is.logical(choices) && !context$in_string) {
    return(completion_items(c("TRUE", "FALSE")))
  }
  NULL
}

# The function that defines the argument being written, and its default.
argument_owner <- function(call, context) {
  if (!nzchar(call$arg) || call$arg == "...") {
    return(NULL)
  }
  # The argument itself isn't among those that are given.
  table <- call_arguments(call, context)
  row <- match(call$arg, table$name)
  if (is.na(row)) {
    return(NULL)
  }
  fn <- attr(table, "functions")[[table$from[[row]]]]
  list(
    fn = fn,
    dots = table$dots[[row]],
    default_text = table$default[[row]],
    default = function_formals(fn$fn)[[call$arg]]
  )
}

# The choices that a default value lists, for match.arg().
argument_choices <- function(default, fn) {
  if (is.logical(default) && length(default) == 1L && !is.na(default)) {
    return(TRUE)
  }
  # As p.adjust(method = p.adjust.methods).
  if (is.symbol(default) && !is_missing_arg(default) && !is.primitive(fn)) {
    value <- peek(as.character(default), environment(fn))
    return(if (is.character(value) && length(value) > 1L) as.vector(value))
  }
  if (!call_name(default) == "c" || length(default) < 3L) {
    return(NULL)
  }
  values <- as.list(default)[-1L]
  if (all(vapply(values, is.character, NA))) unlist(values, use.names = FALSE)
}

# In Species == "se, or cyl %in% c(": the values of the other side.
comparison_items <- function(context) {
  path <- rev(context$path)
  if (length(path) && call_name(path[[1L]]$call) == "c") {
    path <- path[-1L]
  }
  if (!length(path)) {
    return(no_items())
  }
  node <- path[[1L]]
  if (
    !call_name(node$call) %in% c("==", "!=", "%in%") || length(node$call) != 3L
  ) {
    return(no_items())
  }

  other <- node$call[[if (node$index == 3L) 2L else 3L]]
  value <- known_value(other, context)
  if (is.symbol(other)) {
    column <- column_value(as.character(other), context)
    if (!is.null(column)) {
      value <- column
    }
  }
  values <- if (is.factor(value)) {
    levels(value)
  } else if (is.character(value) && length(value) <= 1e6L) {
    sort(unique(as.vector(value)))
  }
  if (is.null(values) || length(values) > 1000L) {
    return(no_items())
  }
  items_values(context, values)
}

# The variables and functions that can be used there. Those of packages only
# once there is something to look for: there are thousands.
object_items <- function(context) {
  token <- context$token
  items <- list(local_items(context))
  env <- context$env
  while (!identical(env, emptyenv())) {
    package <- is_package_env(env)
    if (!package || nzchar(token)) {
      names <- ls(env, all.names = startsWith(token, "."), sorted = TRUE)
      names <- names[starts_with(names, token)]
      type <- if (package) {
        package_object_types(names, env)
      } else {
        vapply(names, object_type, "", env = env, USE.NAMES = FALSE)
      }
      items <- c(items, list(completion_items(backquote(names), type)))
    }
    env <- parent.env(env)
  }

  if (nzchar(token)) {
    packages <- installed_packages()
    packages <- packages[starts_with(packages, token)]
    items <- c(
      items,
      list(completion_items(keywords, "keyword")),
      if (nchar(token) > 1L) {
        list(completion_items(
          paste0(packages, "::", recycle0 = TRUE),
          "package"
        ))
      }
    )
  }
  do.call(rbind, items)
}

keywords <- c(
  "TRUE",
  "FALSE",
  "NULL",
  "NA",
  "NA_character_",
  "NA_integer_",
  "NA_real_",
  "Inf",
  "NaN",
  "function",
  "if",
  "else",
  "for",
  "while",
  "repeat",
  "break",
  "next"
)

object_type <- function(name, env) {
  if (bindingIsActive(as.symbol(name), env)) {
    return("active binding")
  }
  if (rlang::env_binding_are_lazy(env, name)) {
    return("promise")
  }
  value_type(get(name, envir = env, inherits = FALSE))
}

value_type <- function(x) {
  if (is.function(x)) {
    "function"
  } else if (is.data.frame(x)) {
    "data frame"
  } else if (is.environment(x) && inherits(x, "R6")) {
    "object"
  } else {
    "variable"
  }
}

# Without loading them: the functions of packages are promises at first.
package_object_types <- function(names, env) {
  package <- sub("^package:", "", attr(env, "name", exact = TRUE) %||% "")
  data <- if (package %in% loadedNamespaces()) data_names(asNamespace(package))
  ifelse(names %in% data, "dataset", "function")
}

# The arguments of the functions around the cursor, and what the code before
# it assigns.
local_items <- function(context) {
  arguments <- unlist(lapply(context$path, function(node) {
    if (call_name(node$call) == "function") names(node$call[[2L]])
  }))
  assigned <- unlist(lapply(context$before, \(x) assignment(x)$name))
  names <- setdiff(unique(c(arguments, assigned)), c("...", placeholder))
  completion_items(backquote(as.character(names)), "variable")
}
