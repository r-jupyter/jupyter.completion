# R's own parser, on code that isn't finished: a placeholder takes the place
# of what is being written, and what is open is closed. The result is R's: it
# knows about pipes, operators and formulas.

placeholder <- ".__cursor__."
placeholder_symbol <- as.symbol(placeholder)

# The expressions of the code, with the placeholder at the cursor, or NULL.
parse_at <- function(at) {
  mark <- switch(
    at$quote,
    "\"" = ,
    "'" = paste0("\"", placeholder, "\""),
    placeholder
  )
  # A pipe wants a call on its right.
  for (mark in c(mark, paste0(mark, "()"))) {
    exprs <- parse_recover(at$before, mark, at$after)
    if (!is.null(exprs)) {
      return(exprs)
    }
  }
  NULL
}

# What ends the code after the cursor: the code itself up to where the
# brackets that are open there close, if they do, and otherwise what is
# missing.
code_until_closed <- function(after, open) {
  if (!length(open)) {
    return("")
  }

  missing <- paste(rev(closing[open]), collapse = "")
  tokens <- lex(after)
  tokens <- tokens[tokens$type == "bracket", ]
  level <- open
  for (i in seq_len(nrow(tokens))) {
    bracket <- tokens$text[[i]]
    if (bracket %in% names(closing)) {
      level <- c(level, bracket)
    } else if (closes(level[[length(level)]], bracket)) {
      level <- level[-length(level)]
    } else {
      return(missing)
    }
    if (!length(level)) {
      body <- if (open[[1L]] == "if(") " NULL"
      return(c(paste0(substr(after, 1L, tokens$end[[i]]), body), missing))
    }
  }
  missing
}

# Parses the code with the mark at the cursor. What is before it can be wrong
# too: then what follows the line of the error is tried.
parse_recover <- function(before, mark, after) {
  for (attempt in 1:5) {
    open <- open_brackets(lex(before))
    for (end in c(after, code_until_closed(after, open))) {
      exprs <- tryCatch(
        parse(text = paste0(before, mark, end), keep.source = TRUE),
        error = identity
      )
      if (is.expression(exprs)) {
        return(exprs)
      }
    }

    line <- exprs$lineno %||% parse_error_line(conditionMessage(exprs))
    lines <- strsplit(before, "\n", fixed = TRUE)[[1L]]
    if (is.na(line) || line >= length(lines) + endsWith(before, "\n")) {
      return(NULL)
    }
    before <- substr(
      before,
      sum(nchar(lines[seq_len(line)]) + 1L) + 1L,
      nchar(before)
    )
  }
  NULL
}

parse_error_line <- function(message) {
  line <- regmatches(message, regexec("^<text>:([0-9]+):", message))[[1L]]
  if (length(line)) as.integer(line[[2L]]) else NA_integer_
}

is_placeholder <- function(x) {
  identical(x, placeholder_symbol) || identical(x, placeholder)
}

is_missing_arg <- function(x) {
  is.symbol(x) && identical(x, quote(expr = ))
}

# The calls around the placeholder, from the outermost: each with the call,
# the index of the element that has the placeholder, and whether it is its
# name. NULL when it isn't there.
find_path <- function(x) {
  if (is_placeholder(x)) {
    return(list())
  }
  if (!is.call(x) && !is.pairlist(x) && !is.expression(x)) {
    return(NULL)
  }

  named <- match(placeholder, names(x))
  if (!is.na(named)) {
    return(list(list(call = x, index = named, named = TRUE)))
  }

  for (i in seq_along(x)) {
    if (is_missing_arg(x[[i]])) {
      next
    }
    path <- find_path(x[[i]])
    if (!is.null(path)) {
      return(c(list(list(call = x, index = i, named = FALSE)), path))
    }
  }
  NULL
}

# magrittr's pipes, as R's parser does with |>.
magrittr_pipes <- c("%>%", "%T>%", "%<>%", "%!>%")

expand_pipes <- function(x) {
  if (!is.call(x)) {
    return(x)
  }

  for (i in seq_along(x)) {
    if (!is_missing_arg(x[[i]]) && is.call(x[[i]])) {
      x[[i]] <- expand_pipes(x[[i]])
    }
  }

  if (length(x) != 3L || !call_name(x) %in% magrittr_pipes) {
    return(x)
  }
  lhs <- x[[2L]]
  rhs <- x[[3L]]
  if (is.symbol(rhs)) {
    return(as.call(list(rhs, lhs)))
  }
  if (!is.call(rhs) || call_name(rhs) %in% c("{", "(", "function", "$")) {
    return(x)
  }

  dots <- vapply(as.list(rhs)[-1L], identical, NA, quote(.))
  if (any(dots)) {
    rhs[[which(dots)[[1L]] + 1L]] <- lhs
    return(rhs)
  }
  as.call(append(as.list(rhs), list(lhs), after = 1L))
}

# The name of the function that a call calls, "" when it isn't a name.
call_name <- function(x) {
  if (is.call(x) && is.symbol(x[[1L]])) as.character(x[[1L]]) else ""
}

# The same, without the package it may come with.
call_function_name <- function(x) {
  if (is.call(x) && call_name(x[[1L]]) %in% c("::", ":::")) {
    return(as.character(x[[1L]][[3L]]))
  }
  call_name(x)
}

operators <- c(
  "+",
  "-",
  "*",
  "/",
  "^",
  "%%",
  "%/%",
  "%in%",
  "%o%",
  "%*%",
  "%||%",
  "==",
  "!=",
  "<",
  ">",
  "<=",
  ">=",
  "&",
  "&&",
  "|",
  "||",
  "!",
  "~",
  ":",
  "?",
  "<-",
  "<<-",
  "=",
  "(",
  "[",
  "[[",
  "$",
  "@",
  "::",
  ":::",
  "if",
  "for",
  "while",
  "repeat"
)

is_operator <- function(x) {
  name <- call_name(x)
  name %in% operators || grepl("^%.*%$", name)
}
