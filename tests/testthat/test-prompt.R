announce <- function(kernel) {
  kernel$frontend_announce(list(
    "r-jupyter.completion" = list(protocols = 1)
  ))
}

# What the frontend writes at the prompt, from what R gave it.
question <- function(opened, code, method = "complete", id = "1") {
  values <- c(
    id = id,
    method = method,
    code = utils::URLencode(code, reserved = TRUE),
    cursor_pos = nchar(code)
  )
  text <- opened$data$question
  for (name in names(values)) {
    text <- sub(paste0("{", name, "}"), values[[name]], text, fixed = TRUE)
  }
  text
}

ask <- function(opened, code, ..., env = parent.frame()) {
  eval(parse(text = question(opened, code, ...)), env)
}

test_that("the frontend asks at a browser prompt, in the frame", {
  kernel <- local_frontend()
  announce(kernel)
  flowers <- transform(iris, ratio = Sepal.Length / Sepal.Width)
  trapped()
  kernel$browser_prompt(list(list(call = quote(f()), env = environment())))
  comm <- kernel$comms(prompt_target)[[1]]
  opened <- kernel$sent(comm)[[1]]
  expect_match("Browse[2]> ", opened$data$prompt)
  expect_no_match("Name: ", opened$data$prompt)

  before <- ls(all.names = TRUE)
  expect_silent(ask(opened, "flowers$ra"))
  ask(opened, "subset(flowers, Species == \"set", id = "2")
  ask(opened, "acti", id = "3")
  ask(
    opened,
    "\u00e9t\u00e9 <- 'a\\\\%'; cor(flowers, method = ",
    "inspect",
    "4"
  )
  expect_setequal(ls(all.names = TRUE), c(before, "before"))

  sent <- lapply(kernel$sent(comm)[-1], `[[`, "data")
  expect_identical(vapply(sent, `[[`, "", "id"), as.character(1:4))
  expect_identical(sent[[1]]$reply$matches[[1]], "ratio")
  expect_identical(sent[[2]]$reply$matches[[1]], "setosa")
  expect_true("active" %in% unlist(sent[[3]]$reply$matches))
  expect_match(
    sent[[4]]$reply$data[["text/plain"]],
    "argument of cor()",
    fixed = TRUE
  )
})

test_that("there is a comm while R is stopped, however often it prompts", {
  kernel <- local_frontend()
  kernel$browser_prompt()
  expect_length(kernel$comms(prompt_target), 0)

  announce(kernel)
  kernel$browser_prompt()
  kernel$browser_prompt()
  comms <- kernel$comms(prompt_target)
  expect_length(comms, 1)
  kernel$browser_prompt(NULL)
  sent <- kernel$sent(comms[[1]])
  expect_identical(vapply(sent, `[[`, "", "type"), c("open", "close"))
  expect_null(the$prompt)
})

test_that("the frontend knows the calls that led there", {
  kernel <- local_frontend()
  announce(kernel)
  frame <- function(call) list(call = call, env = environment())
  outer <- frame(quote(pkg::outer(1)))
  kernel$browser_prompt(list(outer))
  kernel$browser_prompt(list(outer))
  kernel$browser_prompt(list(frame(quote((function(x) x)(1))), outer))
  sent <- kernel$sent(kernel$comms(prompt_target)[[1]])
  expect_length(sent, 2)
  expect_identical(sent[[1]]$data$calls, list("pkg::outer()"))
  expect_identical(sent[[2]]$data$calls, list("pkg::outer()", "<anonymous>()"))

  # The values of a call aren't looked at.
  expect_identical(
    prompt_calls(list(frame(as.call(list(as.name("f"), iris))))),
    list("f()")
  )
})

test_that("a question is answered when completion fails", {
  kernel <- local_frontend()
  announce(kernel)
  kernel$browser_prompt()
  comm <- kernel$comms(prompt_target)[[1]]
  local_mocked_bindings(answer_complete = function(...) stop("no {luck}"))
  ask(kernel$sent(comm)[[1]], "a")
  expect_identical(kernel$sent(comm)[[2]]$data, list(id = "1", reply = NULL))
  expect_match(kernel$logs()[[1]]$message, "no {luck}", fixed = TRUE)
})

test_that("a question doesn't change the last value", {
  kernel <- local_frontend()
  announce(kernel)
  kernel$browser_prompt()
  expect_identical(prompt_answer("1", "complete", "a", 1L), base::.Last.value)
})
