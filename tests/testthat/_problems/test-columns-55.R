# Extracted from test-columns.R:55

# setup ------------------------------------------------------------------------
library(testthat)
test_env <- simulate_test_env(package = "jupyter.completion", path = "..")
attach(test_env, warn.conflicts = FALSE)

# test -------------------------------------------------------------------------
skip_if_not_installed("ggplot2")
plot <- "ggplot2::ggplot(mtcars, ggplot2::aes(mpg, cyl)) + "
expect_identical(
  completions(paste0(plot, "ggplot2::facet_wrap(~ cy"), "column"),
  "cyl"
)
expect_true(
  "stroke = " %in%
    completions(paste0(plot, "ggplot2::geom_point(ggplot2::aes("))
)
expect_identical(
  completions(paste0(plot, "ggplot2::geom_point(ggplot2::aes(x), si")),
  "size = "
)
