# Extracted from test-objects.R:43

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
new_classes()
expect_identical(
  completions("Sub$new(", "argument"),
  c("size = ", "verbose = ")
)
expect_identical(completions("Sub$new(1)$push(1)$clear()$pu"), "push")
expect_identical(completions("s <- Sub$new(1)\ns$pu"), "push")
