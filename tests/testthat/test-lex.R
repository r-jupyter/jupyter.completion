test_that("tokens are found in code that isn't finished", {
  tokens <- lex("f(x, 'a) # b', r\"(c)\") # )\n'd")
  expect_identical(
    tokens$type,
    c(
      "name",
      "bracket",
      "name",
      "other",
      "string",
      "other",
      "raw",
      "bracket",
      "comment",
      "string_open"
    )
  )
  expect_identical(tokens$text[tokens$type == "raw"], "r\"(c)\"")

  expect_identical(lex("a # b)")$type, c("name", "comment"))
  expect_identical(
    lex("`d e` %in% 1e5L")$type,
    c("backtick", "special", "number")
  )
  expect_identical(nrow(lex("")), 0L)
})

test_that("brackets that are open are found", {
  open <- function(code) open_brackets(lex(code))
  expect_identical(open("f(x, { y[[1"), c("(", "{", "[", "["))
  expect_identical(open("f(x)[1] '('"), character())
  expect_identical(open(")"), character())
  expect_identical(open("if (a) function(b, (c"), c("if(", "("))
})

test_that("the token at the cursor is found", {
  at <- cursor_at("mean(été + 1)", 7L)
  expect_identical(at$token, "ét")
  expect_identical(at$start, 5L)
  expect_identical(at$after, " + 1)")

  at <- cursor_at("f('ab c', d)", 5L)
  expect_identical(at$quote, "'")
  expect_identical(at$token, "ab")
  expect_identical(at$after, ", d)")

  at <- cursor_at("f(r\"(a", 6L)
  expect_identical(at$quote, "\"")
  expect_identical(at$token, "a")

  expect_true(cursor_at("1 # a", 5L)$comment)
  expect_false(cursor_at("# a\n", 4L)$comment)
  expect_true(cursor_at("x + 12", 6L)$number)
})
