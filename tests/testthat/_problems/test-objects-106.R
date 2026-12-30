# Extracted from test-objects.R:106

# setup ------------------------------------------------------------------------
library(testthat)
test_env <- simulate_test_env(package = "jupyter.completion", path = "..")
attach(test_env, warn.conflicts = FALSE)

# prequel ----------------------------------------------------------------------
skip_if_not_installed("R6")
new_classes <- function(env = parent.frame()) {
  env$Stack <- R6::R6Class(
    "Stack",
    public = list(
      items = NULL,
      initialize = function(size, verbose = FALSE) NULL,
      push = function(x, times = 1) invisible(self),
      peek = function() NULL
    ),
    private = list(secret = 1),
    active = list(n = function() stop("evaluated"))
  )
  env$Sub <- R6::R6Class(
    "Sub",
    inherit = Stack,
    public = list(clear = function(all = TRUE) {
      self$items <- NULL
      invisible(self)
    })
  )
}

# test -------------------------------------------------------------------------
skip_if_not_installed("S7")
Thing <- S7::new_class(
  "Thing",
  properties = list(
    a = S7::class_numeric,
    computed = S7::new_property(getter = function(self) stop("evaluated"))
  )
)
thing <- Thing(a = 1)
expect_identical(completions("thing@"), c("a", "computed"))
