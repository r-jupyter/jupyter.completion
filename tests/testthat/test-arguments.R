argument_names <- function(code, env = parent.frame()) {
  sub(" = $", "", completions(code, env = env))
}

test_that("arguments of a function are completed, but those given", {
  f <- function(alpha, beta = 2, ...) NULL
  expect_identical(
    completions("f(", "argument"),
    c("alpha = ", "beta = ")
  )
  expect_identical(completions("f(alpha = 1, ", "argument"), "beta = ")
  expect_identical(completions("f(1, ", "argument"), "beta = ")
  # Before its equal sign, and nothing else is possible.
  expect_identical(completions("f(be^ = 1)"), "beta")
  # In a value, they aren't.
  expect_identical(completions("f(alpha = ", "argument"), character())
  expect_identical(completions("f(g(1) + ", "argument"), character())
})

test_that("the method that would be called has its arguments", {
  x <- structure(1, class = "thing")
  gen <- function(x, ...) UseMethod("gen")
  gen.thing <- function(x, special = TRUE, ...) NULL
  gen.default <- function(x, plain = TRUE, ...) NULL
  registerS3method("gen", "thing", gen.thing, envir = environment())
  registerS3method("gen", "default", gen.default, envir = environment())

  expect_identical(completions("gen(x, ", "argument"), "special = ")
  expect_identical(completions("gen(1, ", "argument"), "plain = ")
  expect_identical(completions("x |> gen(", "argument"), "special = ")
  expect_true("na.rm = " %in% completions("mean(", "argument"))
})

test_that("dots are followed to the function that gets them", {
  inner <- function(x, first = 1, given = 2, ...) deepest(...)
  deepest <- function(last = 3) NULL
  outer <- function(x, ...) {
    y <- x + 1
    inner(y, given = 3, ...)
  }
  items <- complete("outer(1, ")
  expect_identical(
    items$text[grepl("argument", items$type)],
    c("first = ", "last = ")
  )
  expect_identical(
    items$type[1:2],
    c("argument of inner()", "argument of deepest()")
  )
})

test_that("an argument that one call gives can go to another", {
  f <- function(x, ...) if (x) g(label = 1, ...) else h(...)
  g <- function(label, ...) NULL
  h <- function(label) NULL
  expect_identical(completions("f(TRUE, ", "argument of h()"), "label = ")
})

test_that("recursive dots end", {
  f <- function(x, ...) if (x) f(!x, ...) else g(...)
  g <- function(y, ...) f(...)
  expect_identical(completions("f(TRUE, ", "argument of g()"), "y = ")
})

test_that("dots go to the function that the user gives", {
  fun <- function(element, scale = 1) NULL
  expect_identical(
    completions("lapply(1:3, fun, ", "argument of fun()"),
    "scale = "
  )
  expect_true(
    "probs = " %in%
      completions("sapply(mtcars, quantile, ", "argument of quantile.default()")
  )
})

test_that("dots of methods and of C code are followed", {
  # plot() again, for a column.
  expect_true(
    "main = " %in% completions("plot(mtcars, ma", "argument of plot.default()")
  )
  expect_true("pch = " %in% completions("plot(1:3, 1:3, pc"))
  expect_true("fileEncoding = " %in% completions("read.csv('x', fil"))
})

test_that("choices are completed", {
  expect_identical(
    completions("cor(1, method = "),
    c("\"pearson\"", "\"kendall\"", "\"spearman\"")
  )
  expect_identical(completions("cor(1, method = 'k"), "kendall")
  expect_true("holm" %in% completions("p.adjust(1, method = '"))
  # Of a function that the dots go to.
  f <- function(...) cor(...)
  expect_true("kendall" %in% completions("f(method = '"))
})

test_that("primitives have arguments", {
  expect_true("na.rm = " %in% completions("sum(1, na"))
})
