# Extracted from test-extend.R:71

# setup ------------------------------------------------------------------------
library(testthat)
test_env <- simulate_test_env(package = "jupyter.completion", path = "..")
attach(test_env, warn.conflicts = FALSE)

# test -------------------------------------------------------------------------
kernel <- hera::local_mock_kernel()
f <- function(alpha) NULL
environment(f) <- globalenv()
local_completion("f", function(context) stop("boom"))
expect_true("alpha = " %in% completions("f("))
