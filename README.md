# jupyter.completion <img src="man/figures/logo.png" align="right" height="139" alt="" />

<!-- badges: start -->
[![Lifecycle: experimental](https://img.shields.io/badge/lifecycle-experimental-orange.svg)](https://lifecycle.r-lib.org/articles/stages.html#experimental)
[![R-CMD-check](https://github.com/r-jupyter/jupyter.completion/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/r-jupyter/jupyter.completion/actions/workflows/R-CMD-check.yaml)
<!-- badges: end -->

Code completion that knows the R session, for notebooks and consoles of the
[xeus-r](https://github.com/jupyter-xeus/xeus-r) kernel. Packages can complete
the arguments of their own functions.

> [!NOTE]
> An experiment, discussed in
> [r-jupyter/roadmap#30](https://github.com/r-jupyter/roadmap/issues/30).

## Use

```r
library(jupyter.completion)
```

Then press Tab while you write code, or Shift + Tab to see what is at the cursor.
JupyterLab does it without an extension. To see what each completion is while
you choose, turn on **Show the documentation panel** in JupyterLab's settings,
under Code Completion.

![The arguments of plot() for a data frame, and the description of the one that is selected](man/figures/arguments.png)

| Code, with the cursor at the end | Completions |
| --- | --- |
| `plot(mtcars, ` | the arguments of `plot.data.frame()`, then those of `plot.default()` and others that its `...` go to |
| `sapply(mtcars, quantile, ` | the arguments of `quantile()` |
| `cor(x, method = ` | `"pearson"`, `"kendall"`, `"spearman"` |
| `mtcars \|> transform(kpl = mpg * 0.4) \|> subset(k` | `kpl`, a column that doesn't exist yet |
| `subset(iris, Species == "` | the levels of `Species` |
| `ggplot(mtcars, aes(mpg, cyl)) + geom_point(aes(` | the aesthetics of points |
| `stack$push(1)$` | the methods, fields and active bindings of an R6 object |
| `Stack$new(` | the arguments of `initialize()` |
| `self$`, in the code of an R6 class | its members, and those it inherits |
| `library(`, `getOption("`, `Sys.getenv("`, `stats::`, `x@`, `x[["` | what you expect |

It reads the whole cell with R's parser, finished or not, and looks at the
variables of the session. It never runs your code: functions aren't called, and
promises and active bindings aren't evaluated.

### At the prompt of `browser()`

While a function is stopped at `browser()`, the kernel can't answer JupyterLab, whose
prompt completes nothing either. The extension
[jupyterlab-r-completion](https://github.com/r-jupyter/jupyterlab-r-completion)
changes that: Tab completes the variables of the function, and what they hold, and
Shift + Tab shows help.

## Complete the functions of your package

Many functions need nothing: their arguments, the choices in a default such as
`c("one", "two")`, and what goes through `...` are found.

For the rest, write a method of `complete_argument()`, whose class is the name of
the function. jupyter.completion only has to be in `Suggests`:

```r
#' @exportS3Method jupyter.completion::complete_argument "mypackage::read_sheet"
`complete_argument.mypackage::read_sheet` <- function(context, ...) {
  switch(
    context$arg,
    path = jupyter.completion::items_files(context, "xlsx"),
    sheet = {
      path <- jupyter.completion::context_value(context, "path")
      if (!is.null(path)) {
        jupyter.completion::items_values(context, sheet_names(path))
      }
    }
  )
}
```

In a notebook, `register_completion()` does it for any function:

```r
register_completion("paint", function(context) {
  if (context$arg == "colour") {
    items_values(context, c("red", "blue"), doc = c("Like fire.", "Like the sea."))
  }
})
```

A method of `complete_members()` completes what follows `$` for a class of
objects.

`complete_code()` and `inspect_code()` show what a user would see, in any R session.
Use them to try a method, and to test it:

```r
head(complete_code("cor(mtcars, meth"), 2)
#>        text     type  doc
#> 1 method =  argument <NA>
#> 2   methods function <NA>

inspect_code("sapply(mtcars, quantile, probs = ")
#> probs = seq(0, 1, 0.25)
#> argument of quantile.default(), through ... of sapply()
#>
#> numeric vector of probabilities with values in [0,1].  (Values up to
#> 2e-14 outside that range are accepted and moved to the nearby
#> endpoint.)
```

## Installation

```r
pak::pak("r-jupyter/jupyter.completion")
```

In a notebook, it needs xeus-r 1.1.0 and hera 1.1.0, which aren't released yet.
With an older kernel, R's own completions stay.
