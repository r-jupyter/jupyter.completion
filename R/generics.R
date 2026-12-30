#' Complete the arguments of your functions
#'
#' @description
#' A package completes the arguments of its functions with methods of
#' `complete_argument()`: one for each function, whose class is the name of the
#' function with its package, such as `"mypackage::read_sheet"`. Many functions
#' need none: arguments, their choices, and those that go through `...` to
#' other functions are found without help.
#'
#' With roxygen2, the package doesn't depend on jupyter.completion, which only
#' has to be in `Suggests`. The method is there when the user has it:
#'
#' ```r
#' #' @exportS3Method jupyter.completion::complete_argument "mypackage::read_sheet"
#' `complete_argument.mypackage::read_sheet` <- function(context, ...) {
#'   switch(
#'     context$arg,
#'     path = jupyter.completion::items_files(context, "xlsx"),
#'     sheet = {
#'       path <- jupyter.completion::context_value(context, "path")
#'       if (!is.null(path)) {
#'         jupyter.completion::items_values(context, sheet_names(path))
#'       }
#'     }
#'   )
#' }
#' ```
#'
#' `register_completion()` does the same in a notebook, for your own functions
#' or for those of a package that has no methods. It takes over a method.
#'
#' @details
#' A method is called while the user types: it must be fast, and change nothing.
#' An error in it is as `NULL`, and is written to the kernel's log.
#'
#' For an S3 generic, methods for `"mypackage::generic.class"` are asked before
#' the one for `"mypackage::generic"`. For an R6 class, the class is
#' `"mypackage::Class$method"`, with `new` for its constructor. When an argument
#' goes to another function through `...`, the method of that function is asked.
#'
#' @param context Where the cursor is: see [context_value()].
#' @param ... For future extensions.
#' @param fun The function, a string: `"package::fun"`, or `"fun"` for a function
#'   of the global environment.
#' @param handler A function of `context`, or `NULL` to remove the one that is
#'   there.
#'
#' @returns `complete_argument()` returns:
#'   * completions, from [completion_items()] or another of the functions there.
#'     They replace those that would be found for the value of the argument. The
#'     names of arguments are still offered.
#'   * `NULL` when the method has nothing to say about this argument.
#'
#'   `register_completion()` returns the handler that it replaces, or `NULL`,
#'   invisibly.
#' @seealso [complete_code()] to try a method, in tests too.
#' @export
#' @examples
#' paint <- function(colour, ...) NULL
#' register_completion("paint", function(context) {
#'   if (context$arg == "colour") {
#'     items_values(context, c("red", "blue"), type = "colour")
#'   }
#' })
#' complete_code("paint(")
#' register_completion("paint", NULL)
complete_argument <- function(context, ...) {
  UseMethod("complete_argument")
}

#' @export
complete_argument.default <- function(context, ...) {
  NULL
}

#' @rdname complete_argument
#' @export
register_completion <- function(fun, handler) {
  if (!rlang::is_string(fun) || !nzchar(fun)) {
    cli::cli_abort(
      "{.arg fun} must be the name of a function, not {.obj_type_friendly {fun}}."
    )
  }
  if (!is.null(handler) && !is.function(handler)) {
    cli::cli_abort(
      "{.arg handler} must be a function or `NULL`, not {.obj_type_friendly {handler}}."
    )
  }
  previous <- the$handlers[[fun]]
  if (is.null(handler)) {
    if (!is.null(previous)) {
      rm(list = fun, envir = the$handlers)
    }
  } else {
    the$handlers[[fun]] <- handler
  }
  invisible(previous)
}

#' Complete what is in an object
#'
#' @description
#' `complete_members()` gives what `$` completes to after an object. Write a
#' method for a class whose `$` finds something else than its names, as
#' [complete_argument()] describes for functions:
#'
#' ```r
#' #' @exportS3Method jupyter.completion::complete_members connection
#' complete_members.connection <- function(x, ...) {
#'   jupyter.completion::completion_items(
#'     table_names(x),
#'     type = "table",
#'     doc = table_comments(x)
#'   )
#' }
#' ```
#'
#' By default, they are the names of lists and data frames, the fields and methods
#' of R6 and reference classes, and what a method of [utils::.DollarNames()]
#' gives for others.
#'
#' @param x The object. Looking at it mustn't change it.
#' @param ... For future extensions.
#' @returns Completions, from [completion_items()]. Names that aren't
#'   syntactic get their backticks later.
#' @export
#' @examples
#' complete_members(list(a = 1, b = "two"))
complete_members <- function(x, ...) {
  UseMethod("complete_members")
}

#' @export
complete_members.default <- function(x, ...) {
  if (is.environment(x) && inherits(x, "R6")) {
    return(r6_items(r6_instance(x)))
  }
  if (inherits(x, "R6ClassGenerator")) {
    return(completion_items(
      c("new", "classname", "public_methods", "public_fields", "active"),
      c("method", rep("field", 4L)),
      c("Makes an object of the class.", rep(NA, 4L))
    ))
  }
  method <- dollar_names_method(x)
  if (!is.null(method)) {
    names <- grep("^\\.", method(x, ""), value = TRUE, invert = TRUE)
    return(completion_items(sub("\\($", "", names), "member"))
  }
  if (is.list(x)) {
    names <- unique(names(x))
    type <- if (is.data.frame(x)) "column" else "element"
    return(completion_items(names[nzchar(names)], type))
  }
  if (is.environment(x)) {
    return(completion_items(ls(x), "variable"))
  }
  no_items()
}

# A method for a class of x, other than those for lists and environments, which
# only give names.
dollar_names_method <- function(x) {
  for (class in class(x)) {
    method <- utils::getS3method(
      ".DollarNames",
      class,
      optional = TRUE,
      envir = asNamespace("utils")
    )
    if (!is.null(method) && !class %in% c("list", "environment", "default")) {
      return(method)
    }
  }
  NULL
}

r6_items <- function(r6) {
  members <- r6$members
  members <- members[members$name != "initialize", ]
  completion_items(members$name, members$kind)
}

# Asks what completes the argument of a call: the handler of the user, then
# the method, for the function that has the argument, then for the others.
# NULL when none has an answer.
ask_argument <- function(context, call, functions) {
  context$arg <- call$arg
  context$args <- call$args
  context$naming <- call$naming
  context$call <- call$call
  for (fn in rev(functions)) {
    if (!nzchar(fn$id)) {
      next
    }
    handler <- the$handlers[[fn$id]] %||%
      utils::getS3method(
        "complete_argument",
        fn$id,
        optional = TRUE,
        envir = asNamespace("jupyter.completion")
      ) %||%
      ggplot2_handler(fn)
    if (is.null(handler)) {
      next
    }
    context$fun <- fn$name
    context$package <- fn$package
    class(context) <- c(fn$id, "completion_context")
    items <- tryCatch(
      check_items(handler(context)),
      error = function(e) {
        log_failure(paste0("complete_argument() of ", fn$id, "()"), e)
        NULL
      }
    )
    if (!is.null(items)) {
      return(items)
    }
  }
  NULL
}

check_items <- function(items) {
  if (is.null(items) || inherits(items, "completion_items")) {
    return(items)
  }
  if (is.character(items)) {
    return(completion_items(items))
  }
  cli::cli_abort(
    "Completions must come from {.fn completion_items}, not be {.obj_type_friendly {items}}."
  )
}

log_failure <- function(what, error) {
  message <- conditionMessage(error)
  if (hera::xeusr_has_capability("log")) {
    hera::xeusr_log("{what} failed: {message}", level = "warning")
  }
}
