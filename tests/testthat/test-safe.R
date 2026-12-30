test_that("completing evaluates nothing of the user", {
  trapped()
  called <- FALSE
  f <- function(...) called <<- TRUE
  l <- list(a = 1)

  for (code in c(
    "active$",
    "lazy$",
    "f()$",
    "l[[f()]]$",
    "active",
    "lazy",
    "mean(active, ",
    "mean(f(), ",
    "subset(lazy, ",
    "plot(active, main = ",
    "f(1, "
  )) {
    expect_no_error(complete(code))
    expect_no_error(popup(code))
  }
  expect_false(called)
  expect_identical(completions("activ", "active binding"), "active")
  expect_identical(completions("laz", "promise"), "lazy")
})

test_that("values are found through extractions", {
  l <- list(df = head(mtcars), e = new.env())
  l$e$inside <- list(deep = 1)
  expect_identical(completions("l$df$cy"), "cyl")
  expect_identical(completions("l[['e']]$inside$"), "deep")
  expect_identical(completions("l$nothing$"), character())
})

test_that("a list with a class whose methods fail is completed", {
  local_mocked_s3_method("$", "broken", function(x, name) stop("called"))
  local_mocked_s3_method("[[", "broken", function(x, i) stop("called"))
  x <- structure(list(a = list(b = 1)), class = "broken")
  expect_identical(completions("x$a$"), "b")
})
