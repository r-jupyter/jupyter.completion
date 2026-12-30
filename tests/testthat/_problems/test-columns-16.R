# Extracted from test-columns.R:16

# setup ------------------------------------------------------------------------
library(testthat)
test_env <- simulate_test_env(package = "jupyter.completion", path = "..")
attach(test_env, warn.conflicts = FALSE)

# test -------------------------------------------------------------------------
code <- "mtcars |> transform(double = cyl * 2) |> subset(dou"
expect_identical(completions(code, "column"), "double")
code <- "mtcars %>% some_verb(double = cyl) %>% other_verb(dou"
expect_identical(completions(code, "column"), "double")
code <- "data <- mtcars |> transform(double = 1)\ndata$dou"
expect_identical(completions(code), "double")
