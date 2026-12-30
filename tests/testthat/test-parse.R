parsed <- function(code) {
  at <- at_cursor(code)
  parse_at(cursor_at(at$code, at$cursor))
}

test_that("unfinished code is finished", {
  expect_identical(parsed("f(a, ^")[[1]], quote(f(a, .__cursor__.)))
  expect_identical(
    parsed("f(a, ^, b = 1)")[[1]],
    quote(f(a, .__cursor__., b = 1))
  )
  expect_identical(parsed("x[[\"a^")[[1]], quote(x[[".__cursor__."]]))
  expect_identical(parsed("a |> ^")[[1]], quote(.__cursor__.(a)))
  expect_identical(parsed("a |> f(b^")[[1]], quote(f(a, .__cursor__.)))
})

test_that("conditions, loops and functions get a body", {
  finished <- function(code) deparse1(parsed(code)[[1]])
  expect_identical(finished("if (a^"), "if (.__cursor__.) NULL")
  expect_identical(finished("if (a^)\n) wrong"), "if (.__cursor__.) NULL")
  expect_identical(finished("while (f(a^"), "while (f(.__cursor__.)) NULL")
  expect_identical(finished("for (i in a^"), "for (i in .__cursor__.) NULL")
  expect_length(parsed("f <- function(x = a^"), 1L)
})

test_that("a word just after the cursor is left out", {
  expect_identical(parsed("f(^abc, b)")[[1]], quote(f(.__cursor__., b)))
})

test_that("what follows is used when it closes the call, and only then", {
  # Another cell line that doesn't close the call.
  exprs <- parsed("f(a^\ng <- 1")
  expect_identical(exprs[[1]], quote(f(.__cursor__.)))
  # A closing bracket, then code that is wrong.
  exprs <- parsed("f(a^, b = 1)\n) wrong")
  expect_identical(exprs[[1]], quote(f(.__cursor__., b = 1)))
})

test_that("code that is wrong before the cursor is left out", {
  exprs <- parsed("wrong ( wrong wrong\nf(a^")
  expect_identical(exprs[[length(exprs)]], quote(f(.__cursor__.)))
  expect_null(parsed("wrong wrong ^"))
})

test_that("magrittr's pipes are calls", {
  expect_identical(expand_pipes(quote(a %>% f(b))), quote(f(a, b)))
  expect_identical(expand_pipes(quote(a %>% f(b, .) %>% g)), quote(g(f(b, a))))
})
