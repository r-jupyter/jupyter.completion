# What is known of a value that isn't there yet: the columns of the data frame
# that a pipeline makes, or the members of the R6 object that new() makes. A
# shape is a list with:
# * value: the value, when the session has it.
# * columns: the names that `$`, or data masking, finds in it.
# * r6: the description of an R6 class (r6.R), for its instances.
# NULL is for what nothing is known of.

shape_of <- function(expr, context, depth = 0L) {
  if (depth > 20L || is_missing_arg(expr)) {
    return(NULL)
  }

  assigned <- if (is.symbol(expr)) shadowing(as.character(expr), context)
  if (!is.null(assigned)) {
    return(shape_of(assigned$expr, assigned$context, depth + 1L))
  }

  value <- known_value(expr, context)
  if (!is_unknown(value)) {
    return(shape_value(value))
  }

  if (is.symbol(expr)) {
    if (as.character(expr) %in% c("self", "private", "super")) {
      r6 <- r6_in_code(as.character(expr), context)
      if (!is.null(r6)) {
        return(list(r6 = r6, columns = r6$members$name))
      }
    }
    return(NULL)
  }

  if (!is.call(expr)) {
    return(NULL)
  }
  if (call_name(expr) == "(") {
    return(shape_of(expr[[2L]], context, depth + 1L))
  }

  r6 <- r6_result(expr, context, depth)
  if (!is.null(r6)) {
    return(list(r6 = r6, columns = r6$members$name))
  }

  columns <- call_columns(expr, context, depth + 1L)
  if (length(columns)) {
    type <- if (call_function_name(expr) == "list") "element" else "column"
    list(columns = columns, type = type)
  }
}

shape_value <- function(value) {
  columns <- if (is.list(value)) names(value)
  list(value = value, columns = columns[nzchar(columns)])
}

constructors <- c("data.frame", "tibble", "data.table", "list")

# The columns that a call may give: those of its data, and those it names. A
# function that drops some of them still gets them all, which is better than
# nothing.
call_columns <- function(expr, context, depth) {
  if (is_operator(expr) || call_name(expr) %in% c("{", "function")) {
    return(NULL)
  }

  args <- as.list(expr)[-1L]
  named <- names(args) %||% rep("", length(args))
  if (call_function_name(expr) %in% constructors) {
    return(setdiff(named, c("", "stringsAsFactors", "check.names")))
  }
  if (!length(args)) {
    return(NULL)
  }

  data <- NULL
  for (i in seq_along(args)) {
    if (i == 1L || named[[i]] %in% c("data", ".data", "x", "y")) {
      data <- c(data, shape_of(args[[i]], context, depth)$columns)
    }
  }
  if (is.null(data)) {
    return(NULL)
  }
  added <- setdiff(named, c("", placeholder, call_formals(expr, context)))
  unique(c(data, added))
}

# The names of the formals of the function that a call calls.
call_formals <- function(expr, context) {
  fn <- known_function(expr[[1L]], context)
  if (is_unknown(fn)) character() else names(function_formals(fn))
}

# What the code before the cursor gives to a name that isn't a variable of the
# user yet: `data <- read()` hides the function data() of utils.
shadowing <- function(name, context) {
  env <- context$env
  while (!identical(env, emptyenv()) && !is_package_env(env)) {
    if (exists(name, envir = env, inherits = FALSE)) {
      return(NULL)
    }
    env <- parent.env(env)
  }
  assigned_in_code(name, context)
}

# The last value that the code before the cursor gives to name: that of a cell
# that hasn't run yet.
assigned_in_code <- function(name, context) {
  statements <- context$before
  for (i in rev(seq_along(statements))) {
    target <- assignment(statements[[i]])
    if (!is.null(target) && identical(target$name, name)) {
      context$before <- statements[seq_len(i - 1L)]
      return(list(expr = target$value, context = context))
    }
  }
  NULL
}

assignment <- function(expr) {
  if (!call_name(expr) %in% c("<-", "=", "<<-") || length(expr) != 3L) {
    return(NULL)
  }
  if (!is.symbol(expr[[2L]]) && !is.character(expr[[2L]])) {
    return(NULL)
  }
  list(name = as.character(expr[[2L]]), value = expr[[3L]])
}

# The function that expr is, or unknown.
known_function <- function(expr, context, depth = 0L) {
  if (is.character(expr)) {
    expr <- as.symbol(expr)
  }
  if (is.symbol(expr)) {
    name <- as.character(expr)
    if (!nzchar(name) || is_placeholder(expr)) {
      return(unknown)
    }
    assigned <- shadowing(name, context)
    if (!is.null(assigned) && depth < 10L) {
      fn <- known_function(assigned$expr, assigned$context, depth + 1L)
      if (!is_unknown(fn)) {
        return(fn)
      }
    }
    return(peek_function(name, context$env))
  }

  method <- r6_method(expr, context)
  if (!is.null(method)) {
    return(method)
  }
  value <- known_value(expr, context)
  if (is.function(value)) value else unknown
}

# The formals, those of args() for a primitive.
function_formals <- function(fn) {
  if (is.primitive(fn)) {
    fn <- args(fn)
  }
  if (is.function(fn)) as.list(formals(fn)) else list()
}
