test_that("strings are completed from the function", {
  expect_true("utils" %in% completions("library(uti"))
  expect_true("utils" %in% completions("library('uti"))
  expect_true("\"utils\"" %in% completions("requireNamespace("))
  expect_true("digits" %in% completions("getOption('dig"))
  expect_true("digits = " %in% completions("options(dig"))
  withr::local_envvar(JUPYTER_COMPLETION_TEST = "secret")
  expect_identical(
    completions("Sys.getenv('JUPYTER_COMPLETION"),
    "JUPYTER_COMPLETION_TEST"
  )
  expect_no_match(popup("Sys.getenv('JUPYTER_COMPLETION_TEST"), "secret")
})

test_that("other strings are completed with files", {
  dir <- withr::local_tempdir()
  withr::local_dir(dir)
  dir.create("data")
  file.create("data/a.csv", "data/b.txt", "data/c.rds")
  expect_identical(completions("f('da"), "data/")
  expect_identical(completions("f('data/a"), "data/a.csv")
  expect_identical(completions("readRDS('data/"), "data/c.rds")
  expect_identical(completions("f('https://example.org/"), character())
})

test_that("the exports of packages are completed", {
  expect_true("median" %in% completions("stats::med"))
  expect_true("mtcars" %in% completions("datasets::mt", "dataset"))
  expect_true(".getHelpFile" %in% completions("utils:::.getH"))
  expect_identical(completions("not.a.package::"), character())
})

test_that("names that code defines are completed", {
  expect_true("thing" %in% completions("thing <- 1\nthi"))
  expect_true("alpha" %in% completions("function(alpha) { alp"))
  expect_true("inner" %in% completions("function() {\n  inner <- 1\n  inn"))
  expect_true("function" %in% completions("func", "keyword"))
})

test_that("nothing is completed in comments and numbers", {
  expect_identical(completions("# mea"), character())
  expect_identical(completions("12"), character())
})

test_that("the names of the arguments of a new function are the user's", {
  expect_identical(completions("f <- function(mea"), character())
  expect_identical(completions("f <- function(x, mea^, y) x"), character())
  expect_true("mean" %in% completions("f <- function(x = mea"))
  expect_null(popup("f <- function(not_a_variable"))
})

test_that("a string on its own can be a file", {
  withr::local_dir(withr::local_tempdir())
  file.create("here.txt")
  expect_identical(completions("'he"), "here.txt")
})
