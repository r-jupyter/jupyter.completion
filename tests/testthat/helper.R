# Code with its cursor, marked by a caret: complete("mean(^)").
at_cursor <- function(code) {
  position <- regexpr("^", code, fixed = TRUE)
  if (position == -1L) {
    return(list(code = code, cursor = nchar(code)))
  }
  list(code = sub("^", "", code, fixed = TRUE), cursor = position - 1L)
}

complete <- function(code, env = parent.frame()) {
  at <- at_cursor(code)
  complete_code(at$code, at$cursor, env)
}

completions <- function(code, type = NULL, env = parent.frame()) {
  items <- complete(code, env)
  if (!is.null(type)) {
    items <- items[items$type %in% type, ]
  }
  items$text
}

popup <- function(code, env = parent.frame()) {
  at <- at_cursor(code)
  unclass(inspect_code(at$code, at$cursor, env))
}

# An environment whose bindings fail the test when they are evaluated.
trapped <- function(env = parent.frame()) {
  makeActiveBinding("active", function() stop("evaluated"), env)
  delayedAssign("lazy", stop("evaluated"), assign.env = env)
}

local_completion <- function(fun, handler, env = parent.frame()) {
  previous <- register_completion(fun, handler)
  withr::defer(register_completion(fun, previous), envir = env)
}

local_frontend <- function(env = parent.frame()) {
  kernel <- hera::local_mock_kernel(.local_envir = env)
  frontend_start()
  withr::defer(frontend_stop(), envir = env)
  kernel
}
