# The code up to the cursor. R's parser rejects unfinished code, the usual
# state while typing, so this reads just enough of it, brackets, strings and
# comments, to finish it (parse.R).

token_patterns <- c(
  comment = "#[^\\n]*",
  raw = paste0(
    "[rR](?<q>[\"'])(?<d>-*)(?:",
    "\\([\\s\\S]*?\\)\\k<d>\\k<q>|",
    "\\[[\\s\\S]*?\\]\\k<d>\\k<q>|",
    "\\{[\\s\\S]*?\\}\\k<d>\\k<q>)"
  ),
  raw_open = "[rR][\"']-*[(\\[{][\\s\\S]*$",
  string = "\"(?:[^\"\\\\]|\\\\[\\s\\S])*+\"|'(?:[^'\\\\]|\\\\[\\s\\S])*+'",
  string_open = "[\"'][\\s\\S]*$",
  backtick = "`(?:[^`\\\\]|\\\\[\\s\\S])*+`",
  backtick_open = "`[\\s\\S]*$",
  special = "%[^%\\n]*%",
  number = paste0(
    "(?:0[xX][0-9a-fA-F]+|[0-9]+\\.?[0-9]*|\\.[0-9]+)",
    "(?:[eE][+-]?[0-9]+)?[Li]?"
  ),
  name = "[\\p{L}.][\\p{L}\\p{N}._]*",
  bracket = "[()\\[\\]{}]",
  other = "[^\\s]"
)

token_pattern <- paste0(
  "(*UCP)",
  paste0("(?<", names(token_patterns), ">", token_patterns, ")", collapse = "|")
)

# The tokens of code: their type, text, and first and last characters.
lex <- function(code) {
  found <- gregexpr(token_pattern, code, perl = TRUE)[[1L]]
  if (found[1L] == -1L) {
    return(data.frame(
      type = character(),
      text = character(),
      start = integer(),
      end = integer()
    ))
  }

  groups <- attr(found, "capture.start")[, names(token_patterns), drop = FALSE]
  end <- found + attr(found, "match.length") - 1L
  data.frame(
    type = names(token_patterns)[max.col(groups > 0L, "first")],
    text = substring(code, found, end),
    start = as.integer(found),
    end = as.integer(end)
  )
}

# "if(" stands for the parenthesis of if, for, while and function, which want
# something after them.
closing <- c("(" = ")", "[" = "]", "{" = "}", "if(" = ") NULL")
control <- c("if", "for", "while", "function", "\\")

closes <- function(open, bracket) {
  startsWith(closing[[open]], bracket)
}

# The brackets that tokens leave open. One that closes another kind is left
# out: the code is wrong already, and R's parser says so.
open_brackets <- function(tokens) {
  open <- character()
  for (i in which(tokens$type == "bracket")) {
    bracket <- tokens$text[[i]]
    if (bracket %in% names(closing)) {
      if (bracket == "(" && i > 1L && tokens$text[[i - 1L]] %in% control) {
        bracket <- "if("
      }
      open <- c(open, bracket)
    } else if (length(open) && closes(open[[length(open)]], bracket)) {
      open <- open[-length(open)]
    }
  }
  open
}

# What is at the cursor, after the first `cursor` characters of `code`:
# * token: the name, or the part of a string, that ends at the cursor.
# * start: how many characters are before it.
# * quote: the quote of the string the cursor is in, or a backtick, or "".
# * comment: whether the cursor is in a comment.
# * before, after: the code around the token, without the string's quotes.
cursor_at <- function(code, cursor) {
  prefix <- substr(code, 1L, cursor)
  suffix <- substr(code, cursor + 1L, nchar(code))
  tokens <- lex(prefix)
  n <- nrow(tokens)

  at <- list(
    token = "",
    start = cursor,
    quote = "",
    comment = FALSE,
    number = FALSE,
    before = prefix,
    after = suffix
  )
  # A name that the cursor is in, or just before, is being replaced.
  following <- "(*UCP)^[\\p{L}\\p{N}._]+"
  if (!n) {
    at$after <- sub(following, "", suffix, perl = TRUE)
    return(at)
  }

  last <- tokens[n, ]
  text <- last$text
  touches <- last$end == cursor
  if (last$type == "comment") {
    at$comment <- touches
  } else if (last$type == "name" && touches) {
    at$token <- text
    at$start <- last$start - 1L
    at$before <- substr(code, 1L, at$start)
    at$after <- sub(following, "", suffix, perl = TRUE)
  } else if (last$type %in% c("string_open", "backtick_open", "raw_open")) {
    opening <- if (last$type == "raw_open") {
      regmatches(text, regexpr("^[rR][\"']-*[(\\[{]", text, perl = TRUE))
    } else {
      substr(text, 1L, 1L)
    }
    at$quote <- sub("^[rR]([\"']).*", "\\1", opening)
    at$token <- substr(text, nchar(opening) + 1L, nchar(text))
    at$start <- last$start - 1L + nchar(opening)
    at$before <- substr(code, 1L, last$start - 1L)
    # The rest of the string, if it ends on the same line.
    rest <- paste0("^[^\\n", at$quote, "]*", at$quote)
    at$after <- if (grepl(rest, suffix, perl = TRUE)) {
      sub(rest, "", suffix, perl = TRUE)
    } else {
      sub("^[^\\n]*", "", suffix, perl = TRUE)
    }
  } else if (last$type == "number" && touches) {
    at$number <- TRUE
  } else {
    at$after <- sub(following, "", suffix, perl = TRUE)
  }

  at
}
