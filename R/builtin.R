# Completions for functions of R and of a few packages that have no methods of
# their own yet. They are written as those of any package.

#' @export
`complete_argument.base::library` <- function(context, ...) {
  if (context$arg %in% c("package", "help")) items_packages(context)
}

#' @export
`complete_argument.base::require` <- `complete_argument.base::library`

#' @export
`complete_argument.base::requireNamespace` <- function(context, ...) {
  if (context$arg == "package") items_packages(context, quote = TRUE)
}

#' @export
`complete_argument.base::loadNamespace` <-
  `complete_argument.base::requireNamespace`

#' @export
`complete_argument.utils::packageVersion` <- function(context, ...) {
  if (context$arg == "pkg") items_packages(context, quote = TRUE)
}

#' @export
`complete_argument.base::system.file` <- function(context, ...) {
  if (context$arg == "package") items_packages(context, quote = TRUE)
}

#' @export
`complete_argument.utils::data` <- function(context, ...) {
  if (context$arg == "package") {
    return(items_packages(context, quote = TRUE))
  }
  if (context$arg == "...") {
    packages <- sub("^package:", "", grep("^package:", search(), value = TRUE))
    names <- unlist(lapply(packages, \(x) data_names(asNamespace(x))))
    items_values(context, names, "dataset", quote = FALSE)
  }
}

# Not their values, which can be secrets: a popup may be shared on a screen.
#' @export
`complete_argument.base::Sys.getenv` <- function(context, ...) {
  if (context$arg == "x") {
    items_values(context, names(Sys.getenv()), "environment variable")
  }
}

#' @export
`complete_argument.base::Sys.unsetenv` <- `complete_argument.base::Sys.getenv`

#' @export
`complete_argument.base::Sys.setenv` <- function(context, ...) {
  if (context$arg == "...") {
    items_names(context, names(Sys.getenv()), "environment variable")
  }
}

#' @export
`complete_argument.base::getOption` <- function(context, ...) {
  if (context$arg == "x") {
    items_values(context, names(options()), "option", doc = option_docs())
  }
}

#' @export
`complete_argument.base::options` <- function(context, ...) {
  if (context$arg == "...") {
    items_names(context, names(options()), "option", doc = option_docs())
  }
}

option_docs <- function() {
  vapply(options(), \(x) paste("Now:", summarise(x)), "", USE.NAMES = FALSE)
}

#' @export
`complete_argument.utils::read.csv` <- function(context, ...) {
  if (context$arg == "file") {
    items_files(
      context,
      c("csv", "tsv", "txt", "dat", "gz", "bz2", "xz", "zip")
    )
  }
}

#' @export
`complete_argument.utils::read.table` <- `complete_argument.utils::read.csv`

#' @export
`complete_argument.base::readRDS` <- function(context, ...) {
  if (context$arg == "file") items_files(context, "rds")
}

#' @export
`complete_argument.base::source` <- function(context, ...) {
  if (context$arg == "file") items_files(context, "R")
}

# The aesthetics of the layer that aes() is in.
#' @export
`complete_argument.ggplot2::aes` <- function(context, ...) {
  if (!context$naming) {
    return(NULL)
  }
  items_names(context, layer_aesthetics(context), "aesthetic")
}

layer_aesthetics <- function(context) {
  common <- c(
    "x",
    "y",
    "colour",
    "fill",
    "shape",
    "size",
    "linewidth",
    "linetype",
    "alpha",
    "group",
    "label"
  )
  for (node in rev(context$path)) {
    name <- call_function_name(node$call)
    if (grepl("^geom_", name)) {
      geom <- ggplot2_geom(name)
      if (!is.null(geom)) {
        return(union(geom$aesthetics(), "group"))
      }
    }
  }
  common
}

# Aesthetics of a layer can be set to a value too, through its dots. There are
# too many layers for a method each.
ggplot2_handler <- function(fn) {
  if (fn$package != "ggplot2" || !startsWith(fn$name, "geom_")) {
    return(NULL)
  }
  function(context, ...) {
    geom <- ggplot2_geom(fn$name)
    if (context$arg == "..." && context$naming && !is.null(geom)) {
      names <- setdiff(geom$aesthetics(), c("x", "y", "group"))
      items_names(context, names, "aesthetic")
    }
  }
}

ggplot2_geom <- function(name) {
  camel <- gsub("(^|_)([a-z])", "\\U\\2", name, perl = TRUE)
  geom <- peek(camel, asNamespace("ggplot2"), inherits = FALSE)
  if (inherits(geom, "Geom")) geom
}

# The parameters of par(), which graphics functions take in their dots.
#' @export
`complete_argument.graphics::par` <- function(context, ...) {
  if (context$arg == "...") {
    names <- get(".Pars", envir = asNamespace("graphics"))
    items_names(context, names, "graphical parameter")
  }
}

#' @export
`complete_argument.graphics::title` <- `complete_argument.graphics::par`

#' @export
`complete_argument.graphics::axis` <- `complete_argument.graphics::par`

#' @export
`complete_argument.graphics::plot.xy` <- `complete_argument.graphics::par`
