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
    active = list(n = function() stop("evaluated")),
    parent_env = env
  )
  env$Sub <- R6::R6Class(
    "Sub",
    inherit = Stack,
    public = list(clear = function(all = TRUE) {
      self$items <- NULL
      invisible(self)
    }),
    parent_env = env
  )
}

test_that("objects of R6 classes have their members", {
  new_classes()
  s <- Sub$new(1)
  items <- complete("s$")
  expect_identical(
    setNames(items$type, items$text)[c("push", "items", "n", "clear")],
    c(push = "method", items = "field", n = "active", clear = "method")
  )
  expect_identical(completions("s$push(", "argument"), c("x = ", "times = "))
})

test_that("classes make objects that don't exist yet", {
  new_classes()
  expect_identical(
    completions("Sub$new(", "argument"),
    c("size = ", "verbose = ")
  )
  expect_identical(completions("Sub$new(1)$push(1)$clear()$pu"), "push")
  expect_identical(completions("s <- Sub$new(1)\ns$pu"), "push")
  expect_identical(completions("Sub$new(1)$peek()$"), character())
})

test_that("self and private are known while the class is written", {
  new_classes()
  code <- "R6::R6Class('A', inherit = Stack, private = list(p1 = 1), public = list(
    a = 1, go = function(arg) { "
  expect_setequal(
    completions(paste0(code, "self$")),
    c("go", "a", "push", "peek", "items", "n")
  )
  expect_setequal(completions(paste0(code, "private$")), c("p1", "secret"))
  expect_setequal(
    completions(paste0(code, "super$")),
    c("push", "peek", "items", "n")
  )
  expect_identical(completions(paste0(code, "self$go("), "argument"), "arg = ")
  expect_identical(completions(paste0(code, "ar"), "variable"), "arg")
})

test_that("methods are described, from the class that defines them", {
  new_classes()
  s <- Sub$new(1)
  expect_match(
    popup("s$push"),
    "push(x, times = 1)\nmethod of Stack",
    fixed = TRUE
  )
  expect_match(
    popup("s$push(times = "),
    "argument of Stack$push()",
    fixed = TRUE
  )
  expect_match(
    popup("Sub$new(verbose = "),
    "argument of Stack$new()",
    fixed = TRUE
  )
})

test_that("the help of a method of an R6 class is found", {
  page <- tools::parse_Rd(textConnection(c(
    "\\name{Stack}\\title{Stack}\\section{Methods}{",
    "\\subsection{Method \\code{push()}}{Adds an element.",
    "\\subsection{Usage}{\\preformatted{Stack$push(x)}}",
    "\\subsection{Arguments}{\\describe{\\item{\\code{x}}{The element.}}}}",
    "\\subsection{Method \\code{pop()}}{Removes one.}}"
  )))
  expect_identical(rd_text(rd_r6_arguments(page, "push")$x), "The element.")
  expect_length(rd_r6_arguments(page, "pop"), 0L)
})

test_that("properties and slots follow @", {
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
  expect_identical(completions("Thing(", "argument"), "a = ")

  Point <- methods::setClass("Point", representation(px = "numeric"))
  withr::defer(methods::removeClass("Point"))
  point <- Point(px = 1)
  expect_identical(completions("point@"), "px")
})
