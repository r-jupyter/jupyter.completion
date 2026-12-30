# Extracted from test-extend.R:63

# setup ------------------------------------------------------------------------
library(testthat)
test_env <- simulate_test_env(package = "jupyter.completion", path = "..")
attach(test_env, warn.conflicts = FALSE)

# test -------------------------------------------------------------------------
f <- function(...) NULL
environment(f) <- globalenv()
local_completion("f", function(context) {
  if (context$arg == "...") {
    items_arguments(context, "stats::sd", except = "x")
  }
})
expect_identical(completions("f(na"), "na.rm = ")
