# What code means, without running it. Only names, extractions and constants
# are looked up: no function is called, and no promise or active binding of
# the user is evaluated.

unknown <- structure(list(), class = "completion_unknown")
is_unknown <- function(x) inherits(x, "completion_unknown")

# The value bound to name in env or its parents, or unknown.
peek <- function(name, env, inherits = TRUE) {
  while (!identical(env, emptyenv())) {
    if (exists(name, envir = env, inherits = FALSE)) {
      return(peek_binding(name, env))
    }
    if (!inherits) {
      break
    }
    env <- parent.env(env)
  }
  unknown
}

peek_binding <- function(name, env) {
  if (bindingIsActive(as.symbol(name), env)) {
    return(unknown)
  }
  # The functions and data sets of packages are promises until they are used.
  if (!is_package_env(env) && rlang::env_binding_are_lazy(env, name)) {
    return(unknown)
  }
  tryCatch(
    {
      value <- get(name, envir = env, inherits = FALSE)
      if (is_missing_arg(value)) unknown else value
    },
    error = function(e) unknown
  )
}

is_package_env <- function(env) {
  isNamespace(env) ||
    identical(env, baseenv()) ||
    startsWith(attr(env, "name", exact = TRUE) %||% "", "package:")
}

# The function bound to name, passing over other values, as R does.
peek_function <- function(name, env) {
  while (!identical(env, emptyenv())) {
    if (exists(name, envir = env, inherits = FALSE)) {
      value <- peek_binding(name, env)
      if (is.function(value)) {
        return(value)
      }
    }
    env <- parent.env(env)
  }
  unknown
}

# The value of expr, or unknown.
known_value <- function(expr, context, env = context$env, depth = 0L) {
  if (depth > 20L) {
    return(unknown)
  }
  if (is.symbol(expr)) {
    if (is_missing_arg(expr) || is_placeholder(expr)) {
      return(unknown)
    }
    return(peek(as.character(expr), env))
  }
  if (!is.call(expr)) {
    return(if (is.pairlist(expr) && length(expr)) unknown else expr)
  }

  name <- call_name(expr)
  if (name == "(" && length(expr) == 2L) {
    return(known_value(expr[[2L]], context, env, depth + 1L))
  }
  if (name == "function") {
    # Making a closure runs none of its code.
    return(tryCatch(eval(expr, env), error = function(e) unknown))
  }
  if (name %in% c("::", ":::")) {
    return(namespace_value(expr))
  }
  if (!name %in% c("$", "[[", "@") || length(expr) != 3L) {
    return(unknown)
  }

  field <- expr[[3L]]
  if (name != "[[" && is.symbol(field)) {
    field <- as.character(field)
  }
  if (is_placeholder(field) || !(is.character(field) || is.numeric(field))) {
    return(unknown)
  }
  object <- known_value(expr[[2L]], context, env, depth + 1L)
  if (is_unknown(object)) {
    return(unknown)
  }
  extract_field(object, field, slot = name == "@")
}

# The user names the package, so that loading it is no surprise: R's own
# completer does it too.
namespace_value <- function(expr) {
  package <- as.character(expr[[2L]])
  name <- as.character(expr[[3L]])
  tryCatch(
    {
      ns <- asNamespace(package)
      value <- peek(name, ns, inherits = FALSE)
      if (is_unknown(value)) getExportedValue(package, name) else value
    },
    error = function(e) unknown
  )
}

extract_field <- function(object, field, slot = FALSE) {
  if (slot) {
    if (!field %in% slot_names(object)) {
      return(unknown)
    }
    return(attr(object, field, exact = TRUE) %||% unknown)
  }
  if (isS4(object) && is.environment(object)) {
    object <- as.environment(object)
  }
  if (is.environment(object)) {
    if (!is.character(field)) {
      return(unknown)
    }
    return(peek(field, object, inherits = FALSE))
  }
  if (!is.list(object) && !is.atomic(object)) {
    return(unknown)
  }
  tryCatch(.subset2(object, field) %||% unknown, error = function(e) unknown)
}

slot_names <- function(x) {
  if (inherits(x, "S7_object") && isNamespaceLoaded("S7")) {
    class <- getExportedValue("S7", "S7_class")(x)
    # Not their values: a property can be computed.
    return(names(attr(class, "properties", exact = TRUE)))
  }
  if (isS4(x)) {
    return(methods::slotNames(x))
  }
  character()
}
