#' @keywords internal
#' @importFrom rlang %||%
"_PACKAGE"

the <- new.env(parent = emptyenv())
the$handlers <- new.env(parent = emptyenv())
the$rd <- new.env(parent = emptyenv())
