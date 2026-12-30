# Completion at the prompt of browser(), with the extension
# jupyterlab-r-completion, whose PROTOCOL.md has the messages.
#
# While R waits there, the kernel doesn't read the requests of the frontend.
# What is typed at the prompt still runs, in the frame where R stopped, and comm
# messages still get out. So the frontend asks with code, which it gives as an
# answer to the prompt: a call to prompt_answer(). R then prompts again.

prompt_target <- "r-jupyter.completion"
prompt_protocol_version <- 1L

# The prompts where the frontend can ask, and never elsewhere: readline() would
# take the question for an answer.
prompt_pattern <- "^Browse\\[[0-9]+\\]> $"

# What the frontend writes. The code is percent-encoded: it has no quote, and no
# backslash.
prompt_question <- paste0(
  "jupyter.completion:::prompt_answer(",
  "\"{id}\", \"{method}\", \"{code}\", {cursor_pos})"
)

# In bytes. R reads what is typed 4096 at a time, and would wait for the end of a
# question that is cut.
prompt_max_length <- 4000L

# Called with the calls that led to each prompt of browser(), and with NULL when
# R goes on. R also prompts again after each question: the comm is still open, and
# only tells that R moved.
prompt_on_browser <- function(frames) {
  if (is.null(frames)) {
    prompt_close()
    return(invisible())
  }
  calls <- prompt_calls(frames)
  if (!is.null(the$prompt)) {
    if (!identical(calls, the$prompt_calls)) {
      prompt_send(list(calls = calls))
    }
  } else if (prompt_supported()) {
    comm <- hera::comm_new(prompt_target, description = "completion")
    comm$open(
      data = list(
        version = prompt_protocol_version,
        prompt = prompt_pattern,
        question = prompt_question,
        max_length = prompt_max_length,
        calls = calls
      )
    )
    the$prompt <- comm
  }
  the$prompt_calls <- calls
  invisible()
}

# The functions that led where R stopped, the outermost first, as a list: an array
# even when there is one. Only their names: calls made by do.call() hold their
# values.
prompt_calls <- function(frames) {
  frames <- rev(utils::head(frames, 20L))
  lapply(frames, function(frame) {
    fun <- if (is.call(frame$call)) frame$call[[1L]]
    named <- is.name(fun) ||
      is.character(fun) ||
      rlang::is_call(fun, c("::", ":::", "$", "@"))
    name <- if (named) rlang::as_label(fun) else "<anonymous>"
    paste0(name, "()")
  })
}

# A page may have closed the comm.
prompt_send <- function(data) {
  tryCatch(
    the$prompt$send(data = data),
    xeusr_comm_closed = function(cnd) NULL
  )
  invisible()
}

prompt_supported <- function() {
  hera::frontend_has(prompt_target, protocol = prompt_protocol_version)
}

prompt_close <- function() {
  comm <- the$prompt
  the$prompt <- NULL
  if (!is.null(comm)) {
    comm$close()
  }
  invisible()
}

# Evaluated at the prompt, so its caller is the frame where R stopped. Its value
# is the last one, which R records as .Last.value again: a question leaves
# nothing behind.
prompt_answer <- function(id, method, code, cursor_pos) {
  env <- parent.frame()
  last <- base::.Last.value

  reply <- NULL
  utils::capture.output(tryCatch(
    suppressWarnings(suppressMessages({
      code <- utils::URLdecode(code)
      Encoding(code) <- "UTF-8"
      reply <- switch(
        method,
        complete = answer_complete(code, cursor_pos, env),
        inspect = answer_inspect(code, cursor_pos, env = env)
      )
    })),
    error = function(cnd) {
      hera::xeusr_log(
        "Completion at a browser prompt: {conditionMessage(cnd)}",
        level = "warning"
      )
    }
  ))

  # An answer always: the frontend waits for it.
  prompt_send(list(id = id, reply = reply))
  invisible(last)
}
