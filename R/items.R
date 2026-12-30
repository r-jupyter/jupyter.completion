#' Completions
#'
#' @description
#' `completion_items()` makes completions, for methods of
#' [complete_argument()] and [complete_members()]. The other functions make
#' those that are common:
#'
#' * `items_values()`: strings, such as the choices of an argument. They come
#'   with quotes, unless the cursor is already in a string.
#' * `items_names()`: names for arguments that go to `...`, each followed by
#'   ` = `.
#' * `items_columns()`: the columns of the data frame that the code is about: in
#'   the pipeline, or in the data of the call. As code, or as strings in a
#'   string.
#' * `items_arguments()`: the arguments of another function, for a function
#'   that passes its `...` there in a way that can't be found in its code.
#' * `items_packages()`: the installed packages.
#' * `items_files()`: the files and folders, from what is written.
#'
#' Completions of several kinds are put together with `rbind()`.
#'
#' @param text What is inserted, a character vector.
#' @param type What it is, shown next to it: such as `"value"`, `"column"` or
#'   `"argument"`.
#' @param doc What to show about each while the user chooses: text, or `NA`.
#' @param context The context that the method got (see [context_value()]).
#' @param x Strings.
#' @param fun A function, or its name, such as `"stats::lm"`.
#' @param except The names of arguments that aren't offered.
#' @param extensions The extensions of the files to offer, such as `"csv"`, all by
#'   default. Folders are always offered.
#' @param quote Whether the strings need quotes.
#'
#' @returns A data frame of class `completion_items`.
#' @export
#' @examples
#' completion_items(c("red", "blue"), type = "colour", doc = c("#f00", "#00f"))
completion_items <- function(text, type = "value", doc = NA) {
  text <- as.character(text)
  n <- length(text)
  items <- data.frame(
    text = text,
    type = rep_len(as.character(type), n),
    doc = rep_len(as.character(doc), n)
  )
  class(items) <- c("completion_items", "data.frame")
  items[!is.na(items$text), ]
}

#' @rdname completion_items
#' @export
items_values <- function(context, x, type = "value", doc = NA, quote = TRUE) {
  x <- as.character(x)
  if (isTRUE(context$in_string)) {
    x <- escape(x, context$quote)
  } else if (quote) {
    x <- encodeString(x, quote = "\"", na.encode = FALSE)
  }
  completion_items(x, type, doc)
}

escape <- function(x, quote) {
  encoded <- encodeString(x, quote = quote, na.encode = FALSE)
  substr(encoded, 2L, nchar(encoded) - 1L)
}

#' @rdname completion_items
#' @export
items_names <- function(context, x, type = "argument", doc = NA) {
  if (!isTRUE(context$naming)) {
    return(completion_items(character()))
  }
  suffix <- if (isTRUE(context$has_equal)) "" else " = "
  completion_items(
    paste0(backquote(as.character(x)), suffix, recycle0 = TRUE),
    type,
    doc
  )
}

#' @rdname completion_items
#' @export
items_columns <- function(context) {
  columns <- context_columns(context)
  if (!isTRUE(context$in_string)) {
    return(completion_items(backquote(columns), "column"))
  }
  items_values(context, columns, "column")
}

#' @rdname completion_items
#' @export
items_arguments <- function(context, fun, except = character()) {
  if (is.character(fun)) {
    expr <- str2lang(fun)
    value <- known_function(expr, context)
    if (is_unknown(value)) {
      return(completion_items(character()))
    }
    fun <- new_function(value, call_or_symbol_name(expr))
  } else {
    fun <- new_function(fun)
  }
  table <- arguments_table(list(fun), except = except)
  argument_items(context, table)
}

#' @rdname completion_items
#' @export
items_packages <- function(context, quote = FALSE) {
  items_values(context, installed_packages(), "package", quote = quote)
}

#' @rdname completion_items
#' @export
items_files <- function(context, extensions = NULL) {
  if (!isTRUE(context$in_string)) {
    return(completion_items(character()))
  }
  token <- context$token
  # No request over the network, for a URL or a UNC path.
  if (grepl("^([a-zA-Z][a-zA-Z0-9+.-]+://|//|\\\\\\\\)", token)) {
    return(completion_items(character()))
  }
  folder <- sub("[^/]*$", "", token)
  path <- if (nzchar(folder)) folder else "."
  names <- tryCatch(
    list.files(path, all.files = startsWith(basename_of(token), ".")),
    error = function(e) character()
  )
  names <- setdiff(names, c(".", ".."))
  names <- names[starts_with(names, basename_of(token))]
  names <- utils::head(names, 500L)
  is_folder <- dir.exists(file.path(path, names))
  if (length(extensions)) {
    keep <- is_folder |
      tolower(tools::file_ext(names)) %in% tolower(extensions)
    names <- names[keep]
    is_folder <- is_folder[keep]
  }
  completion_items(
    escape(
      paste0(folder, names, ifelse(is_folder, "/", ""), recycle0 = TRUE),
      context$quote
    ),
    ifelse(is_folder, "folder", "file")
  )
}

basename_of <- function(token) sub("^.*/", "", token)

no_items <- function() completion_items(character())

argument_items <- function(context, table) {
  functions <- attr(table, "functions")
  from <- vapply(
    functions,
    \(fn) if (nzchar(fn$name)) paste0("argument of ", fn$name, "()") else "",
    ""
  )
  type <- ifelse(
    table$dots & nzchar(from[table$from]),
    from[table$from],
    "argument"
  )
  items_names(context, table$name, type)
}

# Names as they are in code.
backquote <- function(x) {
  odd <- make.names(x) != x
  x[odd] <- paste0("`", gsub("([\\\\`])", "\\\\\\1", x[odd]), "`")
  x
}

starts_with <- function(x, prefix) {
  startsWith(tolower(x), tolower(prefix))
}

installed_packages <- function() {
  paths <- .libPaths()
  key <- list(paths, file.mtime(paths))
  if (!identical(the$packages_key, key)) {
    the$packages <- sort(unique(.packages(all.available = TRUE)))
    the$packages_key <- key
  }
  the$packages
}
