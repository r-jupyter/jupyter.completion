local_frontend <- function(env = parent.frame()) {
  kernel <- hera::local_mock_kernel(.local_envir = env)
  frontend_start()
  withr::defer(frontend_stop(), envir = env)
  kernel
}

test_that("the kernel gets the content of a complete_reply", {
  kernel <- local_frontend()
  reply <- kernel$complete("x <- 1\ncor(x, meth")
  expect_identical(reply$matches[[1]], "method = ")
  expect_identical(c(reply$cursor_start, reply$cursor_end), c(14L, 18L))
  expect_identical(
    reply$metadata[["_jupyter_types_experimental"]][[1]],
    list(start = 14L, end = 18L, text = "method = ", type = "argument")
  )
})

test_that("types are short, and don't wrap", {
  expect_identical(
    type_label(c("argument", "argument of f()", "environment variable")),
    c("argument", "f()", "environment\u00a0variable")
  )
})

test_that("nothing to complete is an answer, but code R can't read isn't", {
  kernel <- local_frontend()
  expect_identical(kernel$complete("# mea")$matches, character())
  expect_null(kernel$complete("wrong wrong mea"))
})

test_that("the kernel gets what is at the cursor", {
  kernel <- local_frontend()
  # As JupyterLab asks: the cursor is after the end of the code.
  data <- kernel$inspect("cor(x, method = ", 20L)$data
  expect_match(data[["text/plain"]], "argument of cor()", fixed = TRUE)
  expect_match(data[["text/html"]], "<em>argument of cor()</em>", fixed = TRUE)
  expect_null(kernel$inspect("not_a_variable"))
})
