# The arguments that a call accepts: those of the function, of the method that
# would be called, and of the functions that `...` goes to, and on.

# A function that a call calls: its name and its package, "" when they are
# unknown, and an id, such as "stats::lm", which methods of
# complete_argument() have as class.
new_function <- function(fn, name = "", package = NULL, owner = NULL) {
  package <- package %||% function_package(fn, name)
  id <- if (!is.null(owner)) paste0(owner, "$", name) else name
  if (nzchar(package) && nzchar(id)) {
    id <- paste0(package, "::", id)
  }
  list(fn = fn, name = name, package = package, id = id, owner = owner)
}

function_label <- function(fn) {
  paste0(if (!is.null(fn$owner)) paste0(fn$owner, "$"), fn$name, "()")
}

function_package <- function(fn, name) {
  if (is.primitive(fn)) {
    return("base")
  }
  env <- environment(fn)
  package <- package_of_env(env)
  # Not a function that a function of the package made.
  if (nzchar(package) && nzchar(name)) {
    ns <- asNamespace(package)
    if (!exists(name, envir = ns, inherits = FALSE)) {
      return("")
    }
  }
  package
}

# The functions that a call calls: the function, then the methods for its
# first argument.
called_functions <- function(expr, context) {
  callee <- expr[[1L]]
  fn <- known_function(callee, context)
  if (is_unknown(fn)) {
    return(list())
  }

  if (call_name(callee) == "$") {
    method <- as.character(callee[[3L]])
    value <- shape_of(callee[[2L]], context)$value
    if (inherits(value, "R6ClassGenerator")) {
      r6 <- r6_generator(value)
    } else {
      r6 <- r6_of(callee[[2L]], context)
    }
    if (is.null(r6)) {
      return(list(new_function(fn, method)))
    }
    owner <- r6_owner(r6, if (method == "new") "initialize" else method)
    return(list(new_function(fn, method, owner$package, owner$class)))
  }

  name <- if (call_name(callee) %in% c("::", ":::")) {
    as.character(callee[[3L]])
  } else if (is.symbol(callee)) {
    as.character(callee)
  } else {
    ""
  }
  if (identical(fn, function() NULL)) {
    return(list())
  }
  generic <- new_function(fn, name)
  c(list(generic), dispatched(generic, dispatch_class(expr, context)))
}

# The classes that a generic would dispatch the call on. "default" is always
# among them.
dispatch_class <- function(expr, context) {
  args <- as.list(expr)[-1L]
  args <- args[!(names(args) %||% rep("", length(args))) %in% placeholder]
  if (!length(args) || is_placeholder(args[[1L]])) {
    return("default")
  }
  shape <- shape_of(args[[1L]], context)
  if (!is.null(shape$value)) {
    return(c(.class2(shape$value), "default"))
  }
  # What a pipeline makes is taken for a data frame.
  if (length(shape$columns) && is.null(shape$r6)) {
    return(c("data.frame", "default"))
  }
  c(shape$r6$classname, "default")
}

dispatched <- function(generic, classes) {
  fn <- generic$fn
  if (is.primitive(fn)) {
    return(find_s3_method(generic$name, classes, globalenv()))
  }
  if (inherits(fn, "standardGeneric")) {
    return(s4_method(fn, classes))
  }
  name <- s3_generic_name(body(fn))
  if (is.null(name)) {
    return(list())
  }
  find_s3_method(name, classes, environment(fn))
}

find_s3_method <- function(generic, classes, env) {
  for (class in classes) {
    method <- utils::getS3method(generic, class, optional = TRUE, envir = env)
    if (!is.null(method)) {
      return(list(new_function(
        method,
        paste0(generic, ".", class),
        package_of_env(environment(method))
      )))
    }
  }
  list()
}

s4_method <- function(fn, classes) {
  for (class in setdiff(classes, "default")) {
    method <- tryCatch(
      methods::selectMethod(fn, class, optional = TRUE),
      error = function(e) NULL
    )
    if (is.function(method)) {
      # The method's own arguments, when the generic has only `...` for them.
      local <- body(method)
      method <- if (
        call_name(local) == "{" &&
          length(local) > 1L &&
          identical(assignment(local[[2L]])$name, ".local")
      ) {
        eval(assignment(local[[2L]])$value, environment(method))
      } else {
        as.function(c(formals(method), body(method)), environment(method))
      }
      return(list(new_function(
        method,
        fn@generic,
        attr(fn@generic, "package") %||% ""
      )))
    }
  }
  list()
}

# The generic that UseMethod() names in code, or NULL.
s3_generic_name <- function(code) {
  if (!is.call(code) || call_name(code) == "function") {
    return(NULL)
  }
  if (call_name(code) == "UseMethod") {
    return(if (length(code) > 1L && is.character(code[[2L]])) code[[2L]])
  }
  for (i in seq_along(code)) {
    if (is_missing_arg(code[[i]])) {
      next
    }
    name <- s3_generic_name(code[[i]])
    if (!is.null(name)) {
      return(name)
    }
  }
  NULL
}

# The arguments of functions, in a data frame: name, default, the function
# that defines each (from, an index in the "functions" attribute), and whether
# `...` leads there.
arguments_table <- function(
  functions,
  supplied = list(),
  classes = "default",
  except = character()
) {
  state <- new.env(parent = emptyenv())
  state$functions <- list()
  state$rows <- list()
  state$seen <- except
  state$visited <- character()

  # A method documents its arguments better than its generic.
  dots <- FALSE
  for (fn in rev(functions)) {
    dots <- add_formals(state, fn, dots = FALSE) || dots
  }
  if (dots) {
    fn <- functions[[length(functions)]]
    follow_dots(state, fn, supplied, classes, depth = 1L)
  }

  table <- do.call(rbind, state$rows) %||%
    data.frame(
      name = character(),
      default = character(),
      from = integer(),
      dots = logical()
    )
  attr(table, "functions") <- state$functions
  table
}

# Adds the formals of fn that aren't there yet, and returns whether it has
# `...`.
add_formals <- function(state, fn, dots) {
  formals <- function_formals(fn$fn)
  has_dots <- "..." %in% names(formals)
  state$functions <- c(state$functions, list(fn))
  state$visited <- c(state$visited, fn$id)

  names <- setdiff(names(formals), c(state$seen, "..."))
  # Names such as .Generic aren't for users, but those of purrr are.
  if (length(names)) {
    state$rows <- c(
      state$rows,
      list(data.frame(
        name = names,
        default = vapply(formals[names], default_text, "", USE.NAMES = FALSE),
        from = length(state$functions),
        dots = dots
      ))
    )
    state$seen <- c(state$seen, names)
  }
  has_dots
}

default_text <- function(x) {
  if (is_missing_arg(x)) {
    return("")
  }
  text <- paste(trimws(deparse(x, width.cutoff = 60L)), collapse = " ")
  if (nchar(text) > 200L) paste0(substr(text, 1L, 199L), "\u2026") else text
}

follow_dots <- function(state, fn, supplied, classes, depth) {
  if (depth > 6L) {
    return(invisible())
  }
  targets <- dots_targets(fn, supplied, classes)
  # plot.data.frame() calls stripchart(), pairs() and plot(), depending on the
  # number of columns: the arguments of plot() first.
  generic <- vapply(
    targets,
    \(target) startsWith(fn$name, paste0(target$fn$name, ".")),
    NA
  )
  for (i in order(!generic)) {
    target <- targets[[i]]
    # A method that calls its generic does it with another class.
    remaining <- if (generic[[i]]) classes_after(fn, classes) else classes
    next_functions <- c(
      if (!generic[[i]]) list(target$fn),
      dispatched(target$fn, remaining)
    )
    ids <- vapply(next_functions, \(x) x$id, "")
    if (!length(ids) || all(nzchar(ids) & ids %in% state$visited)) {
      next
    }
    # Given in this call only: another one may take them.
    given <- setdiff(target$except, state$seen)
    state$seen <- c(state$seen, given)
    dots <- FALSE
    for (next_fn in rev(next_functions)) {
      dots <- add_formals(state, next_fn, dots = TRUE) || dots
    }
    if (dots) {
      last <- next_functions[[length(next_functions)]]
      follow_dots(state, last, supplied, remaining, depth + 1L)
    }
    state$seen <- setdiff(state$seen, given)
  }
  invisible()
}

# The functions that fn passes its dots to, each a list with the function and
# the arguments that fn already gives it, which can't come from the dots.
dots_targets <- function(fn, supplied = list(), classes = "default") {
  targets <- code_dots_targets(fn, supplied, classes)
  if (length(targets)) targets else documented_dots_targets(fn)
}

# lapply() and others call their function from C.
function_arguments <- c("FUN", ".f", "f", ".fn", ".fns")

code_dots_targets <- function(fn, supplied, classes) {
  if (is.primitive(fn$fn)) {
    return(list())
  }
  env <- environment(fn$fn)
  formals <- names(formals(fn$fn))
  targets <- list()

  add <- function(callee, call) {
    target <- if (is.function(callee)) {
      new_function(callee, "")
    } else {
      dots_function(callee, env, formals, supplied)
    }
    if (!is.null(target) && takes_arguments(target)) {
      except <- given_arguments(target$fn, call)
      targets[[length(targets) + 1L]] <<- list(fn = target, except = except)
    }
  }
  walk <- function(code) {
    if (!is.call(code)) {
      return()
    }
    name <- call_function_name(code)
    dots <- vapply(as.list(code)[-1L], identical, NA, quote(...))
    if (name == "NextMethod") {
      for (method in next_methods(fn, classes)) {
        targets[[length(targets) + 1L]] <<- list(
          fn = method,
          except = character()
        )
      }
    } else if (
      name == "do.call" && length(code) > 2L && uses_dots(code[[3L]])
    ) {
      add(code[[2L]], NULL)
    } else if (any(dots)) {
      add(code[[1L]], code)
    }
    for (i in seq_along(code)) {
      if (!is_missing_arg(code[[i]])) {
        walk(code[[i]])
      }
    }
  }
  walk(body(fn$fn))

  if (!length(targets)) {
    for (name in intersect(function_arguments, formals)) {
      value <- supplied[[name]]
      if (is.function(value)) {
        # Its first argument is an element.
        first <- names(function_formals(value))[1L]
        targets <- list(list(
          fn = new_function(value, supplied_name(supplied, name)),
          except = setdiff(first, c("...", NA))
        ))
      }
    }
  }
  targets
}

supplied_name <- function(supplied, name) {
  attr(supplied, "names_of", exact = TRUE)[[name]] %||% ""
}

dots_function <- function(callee, env, formals, supplied) {
  if (is.character(callee)) {
    callee <- as.symbol(callee)
  }
  if (is.symbol(callee)) {
    name <- as.character(callee)
    if (name %in% formals) {
      value <- supplied[[name]]
      if (!is.function(value)) {
        return(NULL)
      }
      return(new_function(value, supplied_name(supplied, name)))
    }
    value <- peek_function(name, env)
  } else if (call_name(callee) %in% c("::", ":::")) {
    name <- as.character(callee[[3L]])
    # Following dots loads no package.
    if (!isNamespaceLoaded(as.character(callee[[2L]]))) {
      return(NULL)
    }
    value <- namespace_value(callee)
  } else {
    return(NULL)
  }
  if (is.function(value)) new_function(value, name)
}

# Whether the arguments of a function can be those of `...`: not when it only
# collects them, as list() and rlang's functions.
takes_arguments <- function(target) {
  !target$package %in% c("rlang", "cli") &&
    !target$id %in%
      c(
        "base::missing",
        "base::nargs",
        "base::substitute",
        "base::stop",
        "base::chkDots",
        # Its layers put their dots in one of its arguments.
        "ggplot2::layer"
      ) &&
    length(function_formals(target$fn)) > 0L &&
    !identical(names(function_formals(target$fn)), "...")
}

uses_dots <- function(code) {
  "..." %in% all.names(code, functions = FALSE)
}

given_arguments <- function(fn, call) {
  if (is.null(call)) {
    return(character())
  }
  matched <- tryCatch(
    match.call(if (is.primitive(fn)) args(fn) else fn, call),
    error = function(e) call
  )
  given <- as.list(matched)[-1L]
  names <- names(given) %||% character()
  names[nzchar(names) & !vapply(given, identical, NA, quote(...))]
}

next_methods <- function(fn, classes) {
  after <- classes_after(fn, classes)
  if (identical(after, classes)) {
    return(list())
  }
  suffix <- paste0(".", classes[[length(classes) - length(after)]])
  generic <- substr(fn$name, 1L, nchar(fn$name) - nchar(suffix))
  find_s3_method(generic, after, environment(fn$fn))
}

# The classes that are left after that of a method.
classes_after <- function(fn, classes) {
  for (i in seq_along(classes)) {
    if (endsWith(fn$name, paste0(".", classes[[i]]))) {
      return(classes[-seq_len(i)])
    }
  }
  classes
}

# When the code doesn't tell, the documentation of `...` can: the functions it
# links to.
documented_dots_targets <- function(fn) {
  links <- rd_dots_links(fn)
  targets <- lapply(links, function(link) {
    value <- if (nzchar(link$package)) {
      if (!isNamespaceLoaded(link$package)) {
        return(NULL)
      }
      peek_function(link$name, asNamespace(link$package))
    } else {
      env <- environment(fn$fn)
      peek_function(link$name, if (is.null(env)) globalenv() else env)
    }
    if (!is.function(value)) {
      return(NULL)
    }
    target <- new_function(value, link$name)
    if (takes_arguments(target) && target$id != fn$id) {
      list(fn = target, except = character())
    }
  })
  targets[!vapply(targets, is.null, NA)]
}
