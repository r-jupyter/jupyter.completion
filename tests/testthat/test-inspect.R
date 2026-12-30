test_that("an argument is described, wherever it comes from", {
  expect_match(
    popup("lm(mpg ~ cyl, data = "),
    "^data\nargument of lm\\(\\)\n\nan optional data frame"
  )
  text <- popup("plot(mtcars, main = ")
  expect_match(
    text,
    "argument of plot.default(), through ... of plot()",
    fixed = TRUE
  )
  expect_match(text, "title for the plot", fixed = TRUE)
  expect_match(popup("mean(1, na.rm^ = TRUE)"), "na.rm = FALSE", fixed = TRUE)
})

test_that("a function is described, by its name and in its call", {
  expect_match(popup("me^an(1)"), "Arithmetic Mean", fixed = TRUE)
  text <- popup("mean(")
  expect_match(text, "Arithmetic Mean", fixed = TRUE)
  expect_match(text, "argument of mean", fixed = TRUE)
  expect_match(popup("base::paste"), "paste(..., sep = \" \"", fixed = TRUE)
})

test_that("the comments of a function of the user are its help", {
  f <- eval(
    parse(
      text = c(
        "#' Adds things",
        "#' @param x,y The things,",
        "#'   to add.",
        "f <- function(x, y) x + y"
      ),
      keep.source = TRUE
    ),
    new.env()
  )
  expect_match(popup("f(y = "), "The things,\nto add.", fixed = TRUE)
  expect_match(popup("f"), "Adds things", fixed = TRUE)
})

test_that("values are summarised", {
  x <- c(1.5, 2)
  letters2 <- factor(c("a", "b"))
  expect_match(popup("x"), "numeric [2]: 1.5, 2.0", fixed = TRUE)
  expect_match(popup("letters2"), "2 levels: a, b", fixed = TRUE)
  expect_match(popup("mtcars"), "data.frame with 11 columns", fixed = TRUE)
  expect_match(
    popup("subset(mtcars, cyl"),
    "column\n\nnumeric [32]",
    fixed = TRUE
  )
})

test_that("nothing is found when there is nothing", {
  expect_null(popup(""))
  expect_null(popup("# mean"))
  expect_null(popup("not_a_variable"))
})
