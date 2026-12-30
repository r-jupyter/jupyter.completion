# R6 classes, described without making an instance: a list with
# * classname, package: of the class, for its help.
# * members: a data frame with their name, their kind, "method", "field" or
#   "active", and the class that defines them.
# * fun: a function of a name, that gives the method, or NULL.
# * returns: a function of a name: whether the method returns the object.

r6_generator <- function(gen, private = FALSE, depth = 0L) {
  groups <- if (private) {
    list(method = gen$private_methods, field = gen$private_fields)
  } else {
    list(
      method = gen$public_methods[names(gen$public_methods) != "clone"],
      field = gen$public_fields,
      active = gen$active
    )
  }
  own <- r6_class(
    classname = gen$classname,
    package = package_of_env(gen$parent_env),
    names = lapply(groups, names),
    kinds = names(groups),
    fun = function(name) {
      gen$public_methods[[name]] %||% gen$private_methods[[name]]
    }
  )
  if (is.null(gen$inherit) || depth > 20L) {
    return(own)
  }

  parent <- known_value(gen$inherit, list(), env = gen$parent_env)
  if (!inherits(parent, "R6ClassGenerator")) {
    return(own)
  }
  r6_inherit(own, r6_generator(parent, private, depth + 1L))
}

r6_class <- function(classname, package, names, kinds, fun) {
  list(
    classname = classname %||% "",
    package = package,
    members = data.frame(
      name = as.character(unlist(names, use.names = FALSE)),
      kind = rep(kinds, lengths(names)),
      class = rep(classname %||% "", sum(lengths(names))),
      package = rep(package, sum(lengths(names)))
    ),
    fun = fun
  )
}

r6_inherit <- function(own, parent) {
  inherited <- parent$members[!parent$members$name %in% own$members$name, ]
  own_fun <- own$fun
  own$members <- rbind(own$members, inherited)
  own$fun <- function(name) own_fun(name) %||% parent$fun(name)
  own
}

# The class of an instance: its members, and the class that defines them when
# the generator is found.
r6_instance <- function(x) {
  names <- setdiff(ls(x), "clone")
  kinds <- vapply(
    names,
    function(name) {
      if (bindingIsActive(as.symbol(name), x)) {
        "active"
      } else if (is.function(peek(name, x, inherits = FALSE))) {
        "method"
      } else {
        "field"
      }
    },
    ""
  )
  classname <- class(x)[[1L]]
  enclosing <- x$.__enclos_env__
  env <- if (is.environment(enclosing)) parent.env(enclosing) else globalenv()
  generator <- peek(classname, env)

  r6 <- if (inherits(generator, "R6ClassGenerator")) {
    r6_generator(generator)
  } else {
    r6_class(classname, package_of_env(env), list(), character(), \(name) NULL)
  }
  known <- match(names, r6$members$name)
  members <- r6_class(classname, r6$package, list(names), "field", NULL)$members
  members$kind <- unname(kinds)
  found <- !is.na(known)
  members$class[found] <- r6$members$class[known[found]]
  members$package[found] <- r6$members$package[known[found]]
  r6$members <- members
  r6$fun <- function(name) {
    method <- peek(name, x, inherits = FALSE)
    if (is.function(method)) method
  }
  r6
}

# The class that code is writing, for `self`, `private` and `super` in its
# methods.
r6_in_code <- function(object, context) {
  for (node in rev(context$path)) {
    if (call_function_name(node$call) == "R6Class") {
      return(r6_from_code(node$call, object, context))
    }
  }
  NULL
}

r6_from_code <- function(call, object, context) {
  matched <- as.list(match.call(
    function(
      classname = NULL,
      public = list(),
      private = NULL,
      active = NULL,
      inherit = NULL,
      ...
    ) {},
    call,
    expand.dots = FALSE
  ))
  members_of <- function(x) {
    x <- if (is.call(x)) as.list(x)[-1L] else list()
    x <- x[nzchar(names(x) %||% rep("", length(x)))]
    x[!vapply(x, is_missing_arg, NA)]
  }
  is_method <- function(x) vapply(x, \(e) call_name(e) == "function", NA)

  parent <- if (!is.null(matched$inherit)) {
    known_value(matched$inherit, context)
  }
  parent <- if (inherits(parent, "R6ClassGenerator")) {
    r6_generator(parent, private = object == "private")
  }
  if (object == "super") {
    return(parent)
  }

  members <- members_of(matched[[
    if (object == "private") "private" else "public"
  ]])
  active <- if (object == "self") members_of(matched$active)
  methods <- is_method(members)
  r6 <- r6_class(
    classname = if (is.character(matched$classname)) matched$classname,
    package = "",
    names = list(
      names(members)[methods],
      names(members)[!methods],
      names(active)
    ),
    kinds = c("method", "field", "active"),
    fun = function(name) {
      if (isTRUE(methods[name])) {
        fn <- known_value(members[[name]], context)
        if (is.function(fn)) fn
      }
    }
  )
  if (is.null(parent)) r6 else r6_inherit(r6, parent)
}

# The class of the object that an expression refers to, or NULL.
r6_of <- function(expr, context, depth = 0L) {
  shape <- shape_of(expr, context, depth + 1L)
  value <- shape$value
  if (inherits(value, "R6") && is.environment(value)) {
    return(r6_instance(value))
  }
  shape$r6
}

# The class of the result of a call: new() of a class, or a method that
# returns its object, so that chains are followed.
r6_result <- function(expr, context, depth = 0L) {
  callee <- expr[[1L]]
  if (call_name(callee) != "$" || length(callee) != 3L) {
    return(NULL)
  }
  method <- as.character(callee[[3L]])
  shape <- shape_of(callee[[2L]], context, depth + 1L)
  if (inherits(shape$value, "R6ClassGenerator")) {
    return(if (method == "new") r6_generator(shape$value))
  }

  r6 <- r6_of(callee[[2L]], context, depth)
  if (is.null(r6)) {
    return(NULL)
  }
  if (method == "clone" || returns_self(r6$fun(method))) r6
}

returns_self <- function(fn) {
  if (!is.function(fn)) {
    return(FALSE)
  }
  value <- body(fn)
  if (call_name(value) == "{") {
    value <- value[[length(value)]]
  }
  if (call_name(value) %in% c("invisible", "return") && length(value) == 2L) {
    value <- value[[2L]]
  }
  identical(value, quote(self)) || identical(value, quote(invisible(self)))
}

# The function that `object$method` calls, when object is an R6 object or an
# R6 class, or NULL.
r6_method <- function(expr, context) {
  if (call_name(expr) != "$" || length(expr) != 3L) {
    return(NULL)
  }
  name <- as.character(expr[[3L]])
  if (!length(name) || is_placeholder(expr[[3L]])) {
    return(NULL)
  }
  value <- shape_of(expr[[2L]], context)$value
  if (inherits(value, "R6ClassGenerator")) {
    if (name != "new") {
      return(NULL)
    }
    return(r6_generator(value)$fun("initialize") %||% function() NULL)
  }
  r6 <- r6_of(expr[[2L]], context)
  if (!is.null(r6)) r6$fun(name)
}

# The class that defines a method, and its package: where its help is.
r6_owner <- function(r6, method) {
  row <- match(method, r6$members$name)
  if (is.na(row) || !nzchar(r6$members$class[[row]])) {
    return(list(class = r6$classname, package = r6$package))
  }
  list(class = r6$members$class[[row]], package = r6$members$package[[row]])
}

package_of_env <- function(env) {
  if (!is.environment(env)) {
    return("")
  }
  top <- topenv(env)
  if (isNamespace(top)) {
    return(unname(getNamespaceName(top)))
  }
  if (identical(top, baseenv())) "base" else ""
}
