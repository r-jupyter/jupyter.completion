test_that("columns are found in the data of a call", {
  expect_identical(completions("subset(mtcars, cy", "column"), "cyl")
  expect_identical(completions("lm(mpg ~ cy^, data = mtcars)", "column"), "cyl")
  expect_identical(completions("lm(mpg ~ cy^, mtcars)", "column"), "cyl")
  expect_identical(completions("with(mtcars, mean(cy", "column"), "cyl")
  expect_identical(completions("mean(cy", "column"), character())
})

test_that("columns follow a pipeline, with those it adds", {
  code <- "mtcars |> transform(double = cyl * 2) |> subset(dou"
  expect_identical(completions(code, "column"), "double")
  # A function that doesn't exist yet is no obstacle.
  code <- "mtcars %>% some_verb(double = cyl) %>% other_verb(dou"
  expect_identical(completions(code, "column"), "double")
  code <- "data <- mtcars |> transform(double = 1)\ndata$dou"
  expect_identical(completions(code), "double")
})

test_that("extractors complete names", {
  l <- list(a = 1, `b c` = 2)
  expect_identical(completions("l$"), c("a", "`b c`"))
  expect_identical(completions("l$`b"), "b c")
  expect_identical(completions("l[['"), c("a", "b c"))
  expect_identical(completions("mtcars[, 'cy"), "cyl")
  expect_identical(completions("mtcars[, c('mpg', 'cy"), "cyl")
  expect_true("\"cyl\"" %in% completions("mtcars[["))
})

test_that("the values of a column are completed in a comparison", {
  expect_identical(
    completions("subset(iris, Species == '"),
    c("setosa", "versicolor", "virginica")
  )
  expect_identical(
    completions("subset(iris, Species %in% c('setosa', 'ver"),
    "versicolor"
  )
  expect_identical(completions("iris$Species == 'set"), "setosa")
})

test_that("ggplot2's layers know their data and their aesthetics", {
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
    completions(
      paste0(plot, "ggplot2::geom_point(ggplot2::aes(x), si"),
      "aesthetic"
    ),
    "size = "
  )
})
