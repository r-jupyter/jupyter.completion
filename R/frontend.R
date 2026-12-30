# The answers to the kernel's requests, through hera.

frontend_start <- function() {
  frontend_stop()
  the$stop <- list(
    hera::on_complete_request(answer_complete),
    hera::on_inspect_request(answer_inspect),
    hera::on_browser_prompt(prompt_on_browser)
  )
  invisible()
}

frontend_stop <- function() {
  for (stop_handler in the$stop) {
    stop_handler()
  }
  the$stop <- list()
  prompt_close()
  invisible()
}

# More than anyone reads: the list gets shorter as the user types, and the
# frontend asks again.
max_items <- 1000L

# The content of a complete_reply. JupyterLab reads the types, and what each
# completion inserts, in the metadata: an experimental part of the protocol,
# from IPython.
answer_complete <- function(code, cursor_pos, env = globalenv()) {
  context <- new_context(code, cursor_pos, env)
  # Code that R can't make sense of: R's own completer may still.
  if (!context$parsed && !context$comment && !context$number) {
    return(NULL)
  }
  items <- utils::head(complete_context(context), max_items)
  list(
    matches = items$text,
    cursor_start = context$start,
    cursor_end = context$cursor,
    metadata = list(
      "_jupyter_types_experimental" = unname(Map(
        function(text, type) {
          list(
            start = context$start,
            end = context$cursor,
            text = text,
            type = type
          )
        },
        items$text,
        type_label(items$type)
      ))
    )
  )
}

# JupyterLab wraps long types over the next lines: "argument of quantile()" is
# only "quantile()", and the others don't break.
type_label <- function(type) {
  gsub(" ", "\u00a0", sub("^argument of ", "", type), fixed = TRUE)
}

# The content of an inspect_reply. The panel next to the completions shows the
# text, and Shift + Tab the HTML.
answer_inspect <- function(
  code,
  cursor_pos,
  detail_level = 0L,
  env = globalenv()
) {
  popup <- find_popup(code, cursor_pos, env)
  if (is.null(popup)) {
    return(NULL)
  }
  list(data = list("text/plain" = popup$text, "text/html" = popup$html))
}
