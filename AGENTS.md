# AGENTS.md

Instructions for coding agents and contributors.

## What this is

The R package `jupyter.completion`: answers `complete_request` and
`inspect_request` of the [xeus-r](https://github.com/jupyter-xeus/xeus-r) kernel,
through `on_complete_request()` and `on_inspect_request()` of
[hera](https://github.com/r-jupyter/hera). JupyterLab's own completer shows
the types, and asks for the inspection of the completion that is selected. Only the
prompt of `browser()` needs an extension,
[jupyterlab-r-completion](https://github.com/r-jupyter/jupyterlab-r-completion).

From the cursor to the reply:

- `R/lex.R`: just enough of a lexer to know what is at the cursor, and which
  brackets are open.
- `R/parse.R`: puts a placeholder, `.__cursor__.`, at the cursor, closes what is
  open, and calls R's parser. `find_path()` gives the calls around the placeholder.
- `R/context.R`: the context: the call, the argument being written, the statements
  before.
- `R/safe.R`: the value of an expression, without running it, or `unknown`.
- `R/shape.R`: what is known of a value that doesn't exist yet: the columns of a
  pipeline, the class of an R6 object.
- `R/r6.R`: R6 classes, from a generator, an object, or the code of a class.
- `R/arguments.R`: the functions that a call calls, with S3 dispatch, and the
  arguments they accept. `dots_targets()` finds where `...` goes: in the code, then
  in the documentation.
- `R/columns.R`: the data frame that the code is about.
- `R/complete.R`: the sources of completions, and which apply where.
- `R/generics.R`, `R/items.R`: what packages use to extend it.
- `R/builtin.R`: methods for functions of R and ggplot2, written as those of any
  package.
- `R/rd.R`, `R/inspect.R`: the help of functions and arguments, and the popup.
- `R/frontend.R`: the content of the replies.
- `R/prompt.R`: the prompt of `browser()`, where the kernel can't read requests: the
  frontend asks with code, as an answer to the prompt. The messages are in
  PROTOCOL.md of jupyterlab-r-completion, which changes first.

## Build and check

```r
devtools::document()
devtools::test()
devtools::check()
```

Format with [Air](https://posit-dev.github.io/air/) (`air format .`); CI
checks it. Run R with `LANGUAGE=en`, so that messages are in English.

## Invariants

- **Completing runs nothing of the user.** No function in the code is called, and no
  promise, active binding or computed property is evaluated. The exceptions are
  methods of `complete_argument()`, `complete_members()` and
  `utils::.DollarNames()`, and loading a package that the user names with `::`.
- **Unknown is an answer.** `known_value()` gives `unknown`, not `NULL`, which is a
  value. When nothing is known, offer less rather than guess.
- **Every request is answered**, fast: some tens of milliseconds. The cost
  is bounded, whatever the size of the data. Don't force the lazy bindings of packages to know
  their type.
- `NULL` leaves the request to the kernel, and R's own completer: only for code
  that can't be parsed.
- A method of a package that fails is as if it weren't there. It is logged.
- The values of environment variables are never shown.
- The frontend asks about a completion by inserting it: `inspect_code()` must
  find what `complete_code()` inserts, with the cursor after `arg = `.
- A question at the prompt of `browser()` leaves nothing behind: no variable, no
  output, the same `.Last.value`, and the next step is the same. It is always
  answered.
- It must load and work outside a kernel.
- `R (>= 4.6.0)` in DESCRIPTION and the oldest R in
  `.github/workflows/R-CMD-check.yaml` change together.
