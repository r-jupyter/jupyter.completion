test_that("a handler completes the values of an argument", {
  paint <- function(colour, size = 1, ...) NULL
  environment(paint) <- globalenv()
  seen <- NULL
  local_completion("paint", function(context) {
    seen <<- context
    if (context$arg == "colour") {
      items_values(context, c("red", "blue"), "colour", c("Like fire.", NA))
    }
  })

  expect_identical(completions("paint(colour = "), c("\"red\"", "\"blue\""))
  expect_identical(completions("paint(colour = 'b"), "blue")
  # By position, the names of arguments are still there.
  expect_identical(
    completions("paint("),
    c("\"red\"", "\"blue\"", "colour = ", "size = ")
  )
  expect_match(popup("paint(colour = 'red"), "Like fire.", fixed = TRUE)

  complete("paint('red', si")
  expect_identical(seen$arg, "size")
  expect_true(seen$naming)
  expect_identical(seen$token, "si")
  expect_identical(seen$fun, "paint")
  expect_identical(context_value(seen, "colour"), "red")
  expect_null(context_value(seen, "size"))
})

test_that("a handler gives the names that go to the dots, with their help", {
  set <- function(first, ...) NULL
  environment(set) <- globalenv()
  local_completion("set", function(context) {
    if (context$arg == "...") {
      items_names(context, c("width", "two words"), doc = c("In pixels.", NA))
    }
  })
  expect_identical(
    completions("set(", "argument"),
    c("first = ", "width = ", "`two words` = ")
  )
  expect_match(popup("set(width^ = 1)"), "In pixels.", fixed = TRUE)
})

test_that("the handler of a function that the dots go to is asked", {
  inner <- function(colour) NULL
  environment(inner) <- globalenv()
  outer <- function(...) inner(...)
  local_completion("inner", function(context) {
    if (context$arg == "colour") items_values(context, "red")
  })
  expect_identical(completions("outer(colour = "), "\"red\"")
})

test_that("arguments of another function can be offered", {
  f <- function(...) NULL
  environment(f) <- globalenv()
  local_completion("f", function(context) {
    if (context$arg == "...") {
      items_arguments(context, "stats::sd", except = "x")
    }
  })
  expect_identical(completions("f(na", "argument"), "na.rm = ")
})

test_that("a handler that fails is passed over, and logged", {
  kernel <- hera::local_mock_kernel()
  f <- function(alpha) NULL
  environment(f) <- globalenv()
  local_completion("f", function(context) stop("boom"))
  expect_true("alpha = " %in% completions("f("))
  expect_match(kernel$logs()[[1]]$message, "boom")

  local_completion("f", function(context) 1)
  expect_true("alpha = " %in% completions("f("))
})

test_that("a package completes its functions without depending on this one", {
  skip_on_cran()
  lib <- withr::local_tempdir()
  src <- file.path(withr::local_tempdir(), "completed")
  dir.create(file.path(src, "R"), recursive = TRUE)
  writeLines(
    c(
      "Package: completed",
      "Version: 1.0",
      "Title: T",
      "Description: D.",
      "License: MIT",
      "Author: A",
      "Maintainer: A <a@example.org>"
    ),
    file.path(src, "DESCRIPTION")
  )
  writeLines(
    c(
      "export(read_sheet)",
      "S3method(jupyter.completion::complete_argument, \"completed::read_sheet\")"
    ),
    file.path(src, "NAMESPACE")
  )
  writeLines(
    c(
      "read_sheet <- function(path, sheet) NULL",
      "`complete_argument.completed::read_sheet` <- function(context, ...) {",
      "  if (context$arg == 'sheet') {",
      "    jupyter.completion::items_values(context, c('one', 'two'))",
      "  }",
      "}"
    ),
    file.path(src, "R", "a.R")
  )
  utils::install.packages(src, lib, repos = NULL, type = "source", quiet = TRUE)
  loadNamespace("completed", lib.loc = lib)
  withr::defer(unloadNamespace("completed"))

  expect_identical(
    completions("completed::read_sheet('a', sheet = "),
    c("\"one\"", "\"two\"")
  )
})

test_that("members of a class are completed by its method", {
  local_mocked_s3_method(
    "complete_members",
    "connection_like",
    function(x, ...) {
      completion_items(c("users", "my table"), "table", c("The users.", NA))
    }
  )
  x <- structure(list(internal = 1), class = "connection_like")
  expect_identical(completions("x$"), c("users", "`my table`"))
  expect_match(popup("x$users"), "The users.", fixed = TRUE)
})

test_that("completions that aren't valid are errors", {
  expect_snapshot(error = TRUE, {
    register_completion(1, function(context) NULL)
    register_completion("f", "g")
    check_items(1)
  })
})
