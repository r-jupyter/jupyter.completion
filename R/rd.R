# The help of functions, from the packages' own.

# The help page of a topic, parsed, or NULL. Pages are kept: the same one is
# read for each argument of a function.
rd_page <- function(topic, package) {
  if (!nzchar(topic) || !nzchar(package)) {
    return(NULL)
  }
  key <- paste0(package, "::", topic)
  if (!exists(key, envir = the$rd, inherits = FALSE)) {
    if (length(the$rd) > 200L) {
      the$rd <- new.env(parent = emptyenv())
    }
    the$rd[[key]] <- tryCatch(
      {
        # The parentheses: the values, not the names.
        file <- utils::help((topic), package = (package), help_type = "text")
        if (length(file)) utils_get_help_file(file[[1L]])
      },
      error = function(e) NULL
    )
  }
  the$rd[[key]]
}

# Not exported by utils, but what its own print() method uses.
utils_get_help_file <- function(file) {
  get(".getHelpFile", envir = asNamespace("utils"))(file)
}

rd_tags <- function(x) {
  vapply(x, \(e) attr(e, "Rd_tag", exact = TRUE) %||% "", "")
}

rd_section <- function(rd, tag) {
  found <- which(rd_tags(rd) == tag)
  if (length(found)) rd[[found[[1L]]]]
}

# The page of a function: that of a method, of its generic, or of its class.
function_page <- function(fn) {
  if (!is.null(fn$owner)) {
    return(rd_page(fn$owner, fn$package))
  }
  rd_page(fn$name, fn$package)
}

# The descriptions of the arguments of a function, a named list of Rd.
rd_arguments <- function(fn) {
  rd <- function_page(fn)
  if (is.null(rd)) {
    return(list())
  }
  if (!is.null(fn$owner)) {
    return(rd_r6_arguments(rd, fn$name))
  }
  section <- rd_section(rd, "\\arguments")
  arguments <- rd_items(section)
  # Those that @inheritDotParams documents in `...`.
  nested <- rd_items(rd_find(arguments[["..."]], "\\describe"))
  c(arguments, nested[!names(nested) %in% names(arguments)])
}

rd_items <- function(section) {
  items <- section[rd_tags(section) == "\\item"]
  arguments <- list()
  for (item in items) {
    if (length(item) < 2L) {
      next
    }
    names <- strsplit(rd_text(item[[1L]]), "\\s*,\\s*")[[1L]]
    names <- gsub("^[`\\s]+|[`\\s]+$", "", names, perl = TRUE)
    names[names %in% c("\u2026", "\\dots")] <- "..."
    for (name in names[nzchar(names)]) {
      arguments[[name]] <- item[[2L]]
    }
  }
  arguments
}

# The first element with a tag, at any depth.
rd_find <- function(x, tag) {
  if (identical(attr(x, "Rd_tag", exact = TRUE), tag)) {
    return(x)
  }
  if (is.list(x)) {
    for (element in x) {
      found <- rd_find(element, tag)
      if (!is.null(found)) {
        return(found)
      }
    }
  }
  NULL
}

# The section that roxygen2 writes for a method of an R6 class, or NULL.
rd_r6_method <- function(x, name) {
  if (identical(attr(x, "Rd_tag", exact = TRUE), "\\subsection")) {
    title <- rd_text(x[[1L]])
    names <- if (name == "initialize") {
      "(new|initialize)"
    } else {
      escape_regex(name)
    }
    if (grepl(paste0("^Method .*\\b", names, "\\("), title)) {
      return(x[[2L]])
    }
  }
  if (is.list(x)) {
    for (element in x) {
      found <- rd_r6_method(element, name)
      if (!is.null(found)) {
        return(found)
      }
    }
  }
  NULL
}

rd_r6_arguments <- function(rd, name) {
  rd_items(rd_find(rd_r6_method(rd, name), "\\describe"))
}

escape_regex <- function(x) gsub("([^[:alnum:]_])", "\\\\\\1", x)

# The functions that the documentation of `...` links to.
rd_dots_links <- function(fn) {
  dots <- rd_arguments(fn)[["..."]]
  links <- list()
  walk <- function(x) {
    if (identical(attr(x, "Rd_tag", exact = TRUE), "\\link")) {
      option <- paste(unlist(attr(x, "Rd_option")), collapse = "")
      text <- sub("\\(\\)$", "", rd_text(x))
      # \link[pkg]{fun}, \link[pkg:topic]{text}, \link[=topic]{text}.
      package <- if (startsWith(option, "=")) "" else sub(":.*$", "", option)
      name <- if (grepl("[:=]", option)) {
        sub("^[^:=]*[:=]", "", option)
      } else {
        text
      }
      if (grepl("::", text, fixed = TRUE)) {
        name <- sub("^.*::", "", text)
      }
      links[[length(links) + 1L]] <<- list(name = name, package = package)
    } else if (is.list(x)) {
      for (element in x) {
        walk(element)
      }
    }
  }
  walk(dots)
  links
}

# Rd as text, or as HTML.
rd_text <- function(x) {
  lines <- rd_convert(
    x,
    tools::Rd2txt,
    options = list(
      underline_titles = FALSE,
      code_quote = FALSE,
      # Frontends wrap lines.
      width = 10000L
    )
  )
  lines <- gsub(".\b", "", lines)
  # Paragraphs without the blank lines around them.
  trimws(gsub("\n{3,}", "\n\n", paste(lines, collapse = "\n")))
}

rd_html <- function(x) {
  html <- paste(rd_convert(x, tools::Rd2HTML), collapse = "\n")
  # Links to other help pages, which lead nowhere in a notebook.
  html <- gsub(
    "<a href=\"(?!https?:)[^\"]*\">(.*?)</a>",
    "\\1",
    html,
    perl = TRUE
  )
  trimws(html)
}

rd_convert <- function(x, convert, ...) {
  if (is.null(x) || !length(x)) {
    return("")
  }
  if (is.character(x)) {
    x <- list(x)
    attr(x[[1L]], "Rd_tag") <- attr(x[[1L]], "Rd_tag") %||% "TEXT"
  }
  attributes(x) <- NULL
  class(x) <- "Rd"
  out <- NULL
  con <- textConnection("out", "w", local = TRUE, encoding = "UTF-8")
  on.exit(close(con))
  suppressWarnings(convert(
    x,
    out = con,
    fragment = TRUE,
    outputEncoding = "UTF-8",
    ...
  ))
  on.exit()
  close(con)
  out
}

escape_html <- function(x) {
  x <- gsub("&", "&amp;", x, fixed = TRUE)
  x <- gsub("<", "&lt;", x, fixed = TRUE)
  gsub(">", "&gt;", x, fixed = TRUE)
}

# The roxygen2 comments above a function of the user, for its arguments: a
# named character vector, with the title as "".
comment_arguments <- function(fn) {
  srcref <- attr(fn, "srcref", exact = TRUE)
  file <- attr(srcref, "srcfile", exact = TRUE)
  if (is.null(srcref) || is.null(file)) {
    return(character())
  }
  lines <- tryCatch(
    getSrcLines(file, 1L, srcref[[1L]] - 1L),
    error = function(e) character()
  )
  comments <- character()
  for (line in rev(lines)) {
    if (!grepl("^\\s*#'", line)) {
      break
    }
    comments <- c(sub("^\\s*#' ?", "", line), comments)
  }
  if (!length(comments)) {
    return(character())
  }

  blocks <- split(comments, cumsum(startsWith(comments, "@")))
  docs <- character()
  for (block in blocks) {
    text <- trimws(paste(trimws(block), collapse = "\n"))
    if (grepl("^@param\\s", text)) {
      names <- sub("^@param\\s+(\\S+)[\\s\\S]*$", "\\1", text, perl = TRUE)
      doc <- sub("^@param\\s+\\S+\\s*", "", text, perl = TRUE)
      docs[strsplit(names, ",", fixed = TRUE)[[1L]]] <- doc
    } else if (!startsWith(text, "@") && nzchar(text)) {
      docs[["(title)"]] <- text
    }
  }
  docs
}
