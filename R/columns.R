# The data frame that the code is about: the first argument, or the data, of
# the calls around the cursor, or of the plot that a layer is added to.

context_columns <- function(context) {
  unique(unlist(lapply(data_expressions(context), function(x) {
    if (is.character(x)) x else shape_of(x, context)$columns
  })))
}

# Expressions for data, from the innermost, and the names of the columns that
# the call adds.
data_expressions <- function(context) {
  found <- list()
  for (node in rev(context$path)) {
    name <- call_name(node$call)
    if (name == "{" || !is.call(node$call)) {
      break
    }
    if (name == "+" && node$index == 3L) {
      found <- c(found, data_arguments(first_term(node$call), 0L, context))
    } else if (name == "[" && node$index > 2L) {
      if (context$in_string || is_data_table(node$call[[2L]], context)) {
        found <- c(found, list(node$call[[2L]]))
      }
    } else if (!is_operator(node$call) && !name %in% c("function", "~")) {
      if (node$index > 1L) {
        found <- c(found, data_arguments(node$call, node$index, context))
      }
    }
  }
  found
}

first_term <- function(x) {
  while (call_name(x) == "+" && length(x) == 3L) {
    x <- x[[2L]]
  }
  x
}

data_arguments <- function(call, index, context) {
  if (!is.call(call)) {
    # A plot that a variable holds.
    value <- known_value(call, context)
    data <- if (inherits(value, "ggplot")) plot_data(value)
    return(if (length(names(data))) list(names(data)))
  }

  names <- names(call) %||% rep("", length(call))
  found <- list()
  for (i in seq_along(call)[-1L]) {
    if (i == index || is_missing_arg(call[[i]])) {
      next
    }
    is_data <- names[[i]] %in%
      c("data", ".data") ||
      (i == 2L && !nzchar(names[[i]])) ||
      (names[[i]] == "" && is_data_position(call, i, context))
    if (is_data && is_tabular(call[[i]], context)) {
      found <- c(found, list(call[[i]]))
    }
  }
  # In mutate(data, a = 1, b = a: a column, already.
  if (length(found) && index > 0L) {
    before <- names[seq_len(index - 1L)]
    added <- setdiff(before, c("", placeholder, call_formals(call, context)))
    if (length(added)) {
      found <- c(found, list(added))
    }
  }
  found
}

# lm(mpg ~ cyl, mtcars): the data is the second argument.
is_data_position <- function(call, i, context) {
  fn <- known_function(call[[1L]], context)
  if (is_unknown(fn) || is.primitive(fn)) {
    return(FALSE)
  }
  call[[i]] <- placeholder_symbol
  match_arguments(fn, call)$arg %in% c("data", ".data")
}

is_tabular <- function(expr, context) {
  shape <- shape_of(expr, context)
  if (is.null(shape) || !length(shape$columns) || !is.null(shape$r6)) {
    return(FALSE)
  }
  is.null(shape$value) ||
    is.data.frame(shape$value) ||
    inherits(shape$value, "tbl")
}

is_data_table <- function(expr, context) {
  inherits(shape_of(expr, context)$value, "data.table")
}

plot_data <- function(plot) {
  data <- if (isS4(plot) || !is.list(plot)) {
    attr(plot, "data", exact = TRUE)
  } else {
    .subset2(plot, "data")
  }
  if (is.data.frame(data)) data
}

# A column of the data frame that the code is about, when the session has it.
column_value <- function(name, context) {
  for (expr in data_expressions(context)) {
    data <- source_data(expr, context)
    if (is.data.frame(data) && name %in% names(data)) {
      return(.subset2(data, name))
    }
  }
  NULL
}

# The data frame that a pipeline starts from. What is in a column may have
# changed since: it is good enough for its values and its type.
source_data <- function(expr, context, depth = 0L) {
  if (is.character(expr) || depth > 20L) {
    return(NULL)
  }
  value <- shape_of(expr, context)$value
  if (!is.null(value)) {
    return(value)
  }
  if (is.symbol(expr)) {
    assigned <- assigned_in_code(as.character(expr), context)
    if (is.null(assigned)) {
      return(NULL)
    }
    return(source_data(assigned$expr, assigned$context, depth + 1L))
  }
  if (is.call(expr) && length(expr) > 1L && !is_missing_arg(expr[[2L]])) {
    source_data(expr[[2L]], context, depth + 1L)
  }
}
