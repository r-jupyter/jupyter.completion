#' @rdname complete_code
#' @export
inspect_code <- function(code, cursor = nchar(code), env = globalenv()) {
  popup <- find_popup(code, cursor, env)
  if (is.null(popup)) {
    return(NULL)
  }
  structure(popup$text, class = "completion_popup")
}

#' @export
print.completion_popup <- function(x, ...) {
  lines <- strsplit(x, "\n", fixed = TRUE)[[1L]]
  wrapped <- lapply(lines, function(line) {
    if (nchar(line) > getOption("width")) strwrap(line) else line
  })
  cat(unlist(wrapped), sep = "\n")
  invisible(x)
}

# What to show about what is at the cursor: text and html, or NULL. JupyterLab
# shows it next to the completion that is selected, by asking about the code
# as it would be with it, and with Shift + Tab. The cursor is then after
# `arg = `, or in the middle of a name.
find_popup <- function(code, cursor, env = globalenv()) {
  code <- enc2utf8(code)
  cursor <- max(0L, min(as.integer(cursor), nchar(code)))
  # The whole name that the cursor is in.
  rest <- substr(code, cursor + 1L, nchar(code))
  end <- regexpr("(*UCP)^[\\p{L}\\p{N}._]+", rest, perl = TRUE)
  cursor <- cursor + max(0L, attr(end, "match.length"))

  context <- new_context(code, cursor, env)
  if (context$comment || !context$parsed) {
    return(NULL)
  }

  popup <- if (nzchar(context$token)) token_popup(context)
  popup %||% call_popup(context)
}

token_popup <- function(context) {
  node <- if (length(context$path)) context$path[[length(context$path)]]
  call <- if (length(context$calls)) context$calls[[1L]]
  name <- context$token
  operator <- call_name(node$call)

  if (!context$in_string) {
    if (operator %in% c("::", ":::") && node$index == 3L) {
      expr <- node$call
      expr[[3L]] <- as.symbol(name)
      value <- namespace_value(expr)
      return(value_popup(name, value, as.character(expr[[2L]])))
    }
    if (operator %in% c("$", "@") && node$index == 3L) {
      return(member_popup(name, node$call, context))
    }
    # The name of an argument, unless it is a variable.
    if (!is.null(call) && call$naming) {
      named <- node$named || context$has_equal
      if (named || is_unknown(peek(name, context$env))) {
        popup <- argument_popup(call, name, context)
        if (!is.null(popup)) {
          return(popup)
        }
      }
    }
  }

  if (!is.null(call)) {
    popup <- value_doc_popup(call, name, context)
    if (!is.null(popup)) {
      return(popup)
    }
  }
  if (name %in% context_columns(context)) {
    return(column_popup(name, context))
  }
  if (context$in_string) {
    return(NULL)
  }

  if (length(node) && node$index == 1L) {
    fn <- known_function(as.symbol(name), context)
    if (!is_unknown(fn)) {
      return(value_popup(name, fn))
    }
  }
  value <- known_value(as.symbol(name), context)
  if (is_unknown(value)) {
    value <- shape_of(as.symbol(name), context)$value %||% unknown
  }
  if (is_unknown(value)) NULL else value_popup(name, value)
}

# In a call, after a comma or an equal sign: the argument, and the call.
call_popup <- function(context) {
  # What is in c() is an argument of what calls c().
  call <- if (length(context$calls)) context$calls[[length(context$calls)]]
  if (is.null(call) || !length(call$functions)) {
    return(NULL)
  }
  popup <- if (nzchar(call$arg)) argument_popup(call, call$arg, context)
  if (!is.null(popup) && !call$naming) {
    return(popup)
  }
  # Nothing is written yet: the function first.
  fn <- function_popup(call$functions)
  if (is.null(popup)) {
    return(fn)
  }
  list(
    text = paste0(fn$text, "\n\n----\n\n", popup$text),
    html = paste0(fn$html, "<hr>", popup$html)
  )
}

# The description that a method of complete_argument() gives of a value.
value_doc_popup <- function(call, text, context) {
  context$token <- ""
  items <- value_items(context, call)
  if (is.null(items)) {
    return(NULL)
  }
  bare <- gsub("^[\"'`]|[\"'`]$|\\s*=\\s*$", "", items$text)
  row <- match(text, bare)
  if (is.na(row) || is.na(items$doc[[row]])) {
    return(NULL)
  }
  new_popup(text, items$type[[row]], items$doc[[row]])
}

# An argument: what it is, where it comes from, and its default.
argument_popup <- function(call, arg, context) {
  if (!length(call$functions)) {
    return(NULL)
  }
  if (call$naming && arg != "...") {
    call$args[[arg]] <- NULL
    popup <- value_doc_popup(call, arg, context)
    if (!is.null(popup)) {
      return(popup)
    }
  }
  call$arg <- arg
  owner <- argument_owner(call, context)
  if (is.null(owner)) {
    if (arg != "...") {
      return(NULL)
    }
    owner <- list(fn = call$functions[[length(call$functions)]], dots = FALSE)
  }

  doc <- argument_doc(arg, owner$fn, call$functions)
  signature <- if (nzchar(owner$default_text %||% "")) {
    paste(arg, "=", owner$default_text)
  } else {
    arg
  }
  what <- paste0("argument of ", function_label(owner$fn))
  if (owner$dots) {
    what <- paste0(
      what,
      ", through ... of ",
      function_label(call$functions[[1L]])
    )
  }
  new_popup(signature, what, doc$text, doc$html)
}

# The documentation of an argument, from the function that has it, or from
# those called, whose page may describe it too.
argument_doc <- function(arg, fn, functions = list()) {
  for (candidate in c(list(fn), rev(functions))) {
    comment <- comment_arguments(candidate$fn)
    if (arg %in% names(comment)) {
      return(list(text = comment[[arg]], html = NULL))
    }
    rd <- rd_arguments(candidate)[[arg]]
    if (!is.null(rd)) {
      return(list(text = rd_text(rd), html = rd_html(rd)))
    }
  }
  list(text = NULL, html = NULL)
}

# A function: how it is called, and what it does.
function_popup <- function(functions) {
  first <- functions[[1L]]
  last <- functions[[length(functions)]]
  signature <- call_signature(last)
  where <- if (nzchar(first$package)) {
    paste0("function of ", first$package)
  } else {
    "function"
  }

  if (!is.null(last$owner)) {
    section <- rd_r6_method(function_page(last) %||% list(), last$name)
    text <- if (!is.null(section)) {
      section[seq_len(
        match("\\subsection", rd_tags(section), length(section) + 1L) - 1L
      )]
    }
    return(new_popup(
      signature,
      paste("method of", last$owner),
      if (length(text)) rd_text(text),
      if (length(text)) rd_html(text)
    ))
  }

  rd <- function_page(first) %||% function_page(last)
  if (is.null(rd)) {
    comment <- comment_arguments(first$fn)
    title <- if ("(title)" %in% names(comment)) comment[["(title)"]]
    return(new_popup(signature, where, title))
  }
  title <- rd_section(rd, "\\title")
  description <- rd_section(rd, "\\description")
  new_popup(
    signature,
    where,
    paste0(rd_text(title), "\n\n", rd_text(description)),
    paste0("<p><strong>", rd_html(title), "</strong></p>", rd_html(description))
  )
}

call_signature <- function(fn) {
  formals <- function_formals(fn$fn)
  defaults <- vapply(formals, default_text, "")
  args <- ifelse(
    nzchar(defaults),
    paste(names(formals), "=", defaults),
    names(formals)
  )
  name <- fn$name
  if (name == "new" && !is.null(fn$owner)) {
    name <- paste0(fn$owner, "$new")
  }
  one_line <- paste0(name, "(", paste(args, collapse = ", "), ")")
  if (nchar(one_line) <= 76L) {
    return(one_line)
  }
  paste0(name, "(\n  ", paste(args, collapse = ",\n  "), "\n)")
}

member_popup <- function(name, expr, context) {
  slot <- call_name(expr) == "@"
  object <- expr[[2L]]
  expr[[3L]] <- as.symbol(name)

  method <- if (!slot) r6_method(expr, context)
  if (!is.null(method)) {
    return(function_popup(called_functions(as.call(list(expr)), context)))
  }
  items <- member_items(object, context, slot)
  row <- match(name, items$text)
  value <- known_value(expr, context)
  if (is.na(row)) {
    return(if (!is_unknown(value)) value_popup(name, value))
  }
  doc <- items$doc[[row]]
  if (is_unknown(value)) {
    return(new_popup(name, items$type[[row]], if (!is.na(doc)) doc))
  }
  new_popup(name, items$type[[row]], if (is.na(doc)) summarise(value) else doc)
}

column_popup <- function(name, context) {
  value <- column_value(name, context)
  new_popup(name, "column", if (!is.null(value)) summarise(value))
}

value_popup <- function(name, value, package = NULL) {
  if (is_unknown(value)) {
    return(NULL)
  }
  if (is.function(value)) {
    return(function_popup(list(new_function(value, name, package))))
  }
  new_popup(name, value_type(value), summarise(value))
}

# A few lines about a value, whose cost doesn't depend on its size.
summarise <- function(x) {
  tryCatch(
    summarise_value(x),
    error = function(e) class(x)[[1L]]
  )
}

summarise_value <- function(x) {
  if (is.data.frame(x)) {
    names <- utils::head(names(x), 50L)
    types <- vapply(names, \(name) class(.subset2(x, name))[[1L]], "")
    more <- length(x) - length(names)
    return(paste(
      c(
        # Not nrow(), which can run a query.
        paste0(class(x)[[1L]], " with ", length(x), " columns"),
        paste0("  ", format(names), " <", types, ">"),
        if (more > 0L) paste("  and", more, "more")
      ),
      collapse = "\n"
    ))
  }
  if (is.factor(x)) {
    levels <- utils::head(levels(x), 10L)
    return(paste0(
      "factor with ",
      nlevels(x),
      " levels: ",
      paste(levels, collapse = ", ")
    ))
  }
  if (is.atomic(x) && !is.null(x)) {
    size <- if (is.null(dim(x))) length(x) else paste(dim(x), collapse = " x ")
    first <- utils::head(x, 8L)
    if (!is.null(dim(x))) {
      first <- as.vector(x[seq_len(min(8L, length(x)))])
    }
    values <- if (is.character(first)) {
      encodeString(substr(first, 1L, 40L), quote = "\"")
    } else {
      format(first, digits = 4L, trim = TRUE)
    }
    dots <- if (length(x) > 8L) ", \u2026"
    return(paste0(
      class(x)[[1L]],
      " [",
      size,
      "]: ",
      paste(values, collapse = ", "),
      dots
    ))
  }
  if (is.list(x) && !is.object(x)) {
    return(paste0("list [", length(x), "]"))
  }
  paste0("<", paste(class(x), collapse = "/"), ">")
}

# A popup: the title is code, then what it is, then its description.
new_popup <- function(title, what, text = NULL, html = NULL) {
  if (is.null(text) || !nzchar(text)) {
    text <- NULL
    html <- NULL
  }
  if (is.null(html) && !is.null(text)) {
    html <- paste0(
      "<p style=\"white-space: pre-wrap\">",
      escape_html(text),
      "</p>"
    )
  }
  list(
    text = paste(c(paste0(title, "\n", what), text), collapse = "\n\n"),
    html = paste0(
      "<p><code style=\"white-space: pre-wrap\">",
      escape_html(title),
      "</code></p>",
      "<p><em>",
      escape_html(what),
      "</em></p>",
      html
    )
  )
}
