#!/usr/bin/Rscript
library(tinytest)
library(lwplot)

isWindows <- Sys.info()[["sysname"]] == "Windows"

empty <- ggproto()
expect_true(is.ggproto(empty))
expect_identical(class(empty), c("lwplot_ggproto", "ggproto"))
expect_true(grepl("<ggproto object>", format(empty), fixed = TRUE))
expect_error(ggproto("Bad", NULL, 1), "All members of a ggproto object must be named")
expect_error(ggproto("Bad", `_inherit` = list()), "must be a ggproto object")

Parent <- ggproto("Parent",
  x = 1,
  value = function(self) self$x,
  static = function(x) x + 1,
  null_value = NULL
)
Child <- ggproto("Child", Parent,
  x = 2,
  value = function(self) ggproto_parent(Parent, self)$value() + 10
)

expect_true(inherits(Child, "Child"))
expect_true(inherits(Child, "Parent"))
expect_identical(Child$value(), 12)
expect_identical(Child[["value"]](), 12)
expect_identical(Child$static(2), 3)
expect_identical(Parent$value(), 1)
expect_identical(ggproto_parent(Parent, Child)$x, 1)
expect_null(Child$null_value)
expect_null(Child$missing)

inherited <- as.list(Child)
expect_identical(sort(names(inherited)), sort(c("x", "null_value", "value", "static")))
expect_identical(inherited$x, 2)
expect_null(inherited$super)
expect_identical(sort(names(as.list(Child, inherit = FALSE))), c("value", "x"))

formatted <- format(Child)
expect_true(grepl("<ggproto object: Class Child, Parent>", formatted, fixed = TRUE))
expect_true(grepl("null_value: NULL", formatted, fixed = TRUE))
expect_true(grepl("super:", formatted, fixed = TRUE))
expect_true(grepl("static: function", formatted, fixed = TRUE))

hierarchical <- format(Child, flat = FALSE)
expect_true(grepl("super: <ggproto object: Class Parent>", hierarchical, fixed = TRUE))
expect_true(grepl("x: 1", hierarchical, fixed = TRUE))
expect_true(grepl("x: 2", hierarchical, fixed = TRUE))

nested <- ggproto("Nested",
  child = Parent,
  env = globalenv(),
  values = list(1, 2),
  text = paste(rep("x", 80), collapse = "")
)
nested_output <- format(nested)
expect_true(grepl("child: <ggproto object", nested_output, fixed = TRUE))
expect_true(grepl("env: environment", nested_output, fixed = TRUE))
expect_true(grepl("values: list", nested_output, fixed = TRUE))
expect_true(grepl("text:", nested_output, fixed = TRUE))
expect_true(grepl("...", nested_output, fixed = TRUE))

printed <- capture.output(print(Child))
expect_true(any(grepl("<ggproto object: Class Child, Parent>", printed, fixed = TRUE)))
custom <- ggproto("Custom", print = function(...) cat("custom print\n"))
expect_identical(capture.output(print(custom)), "custom print")

plain <- eval(parse(text = "function(x) x", keep.source = FALSE))
plain_method <- ggproto("Plain", f = plain)$f
plain_output <- capture.output(print(plain_method))
expect_true(any(grepl("<ggproto method>", plain_output, fixed = TRUE)))
expect_true(any(grepl("<Inner function (f)>", plain_output, fixed = TRUE)))

referenced <- eval(parse(text = "function(x) x", keep.source = TRUE))
referenced_output <- format(ggproto("Referenced", f = referenced)$f)
expect_true(grepl("function(x) x", referenced_output, fixed = TRUE))

expect_error(lwplot:::as_lwplot_ggproto(1), "must be a ggproto object")
expect_null(lwplot:::ggproto_super(1))
environment_summary <- new.env(parent = emptyenv())
environment_summary$x <- 1
expect_identical(lwplot:::object_summaries(environment_summary), "x: 1")

if (requireNamespace("ggplot2", quietly = TRUE)) {
  foreign <- ggplot2::ggproto(
    "Foreign",
    x = 1,
    value = function(self) self$x
  )
  adapted <- lwplot:::as_lwplot_ggproto(foreign)
  expect_true(is.ggproto(adapted))
  expect_identical(class(adapted), c("lwplot_ggproto", "Foreign", "ggproto"))
  expect_identical(adapted$x, 1)
  expect_identical(adapted$value(), 1)
  expect_identical(lwplot:::as_lwplot_ggproto(adapted), adapted)

  foreign_child <- ggproto("ForeignChild", foreign, y = 2)
  expect_true(inherits(foreign_child, "Foreign"))
  expect_identical(foreign_child$value(), 1)
  expect_identical(ggproto_parent(foreign, foreign_child)$x, 1)
}

run_ggproto_without_ggplot2 <- function() {
  script <- tempfile(fileext = ".R")
  on.exit(unlink(script), add = TRUE)
  writeLines(c(
    "library(lwplot)",
    "stopifnot(!isNamespaceLoaded('ggplot2'))",
    "foreign <- structure(new.env(parent = emptyenv()), class = c('Foreign', 'ggproto'))",
    "result <- tryCatch(lwplot:::as_lwplot_ggproto(foreign), error = function(e) e)",
    "stopifnot(inherits(result, 'error'))",
    "stopifnot(grepl('A ggplot2 namespace is required', conditionMessage(result), fixed = TRUE))"
  ), script)
  output <- system2(
    file.path(R.home("bin"), "Rscript"), script,
    env = paste0("R_LIBS=", paste(.libPaths(), collapse = .Platform$path.sep)),
    stdout = TRUE, stderr = TRUE
  )
  status <- attr(output, "status")
  if (is.null(status)) status <- 0L
  expect_identical(status, 0L)
}
if (!isWindows) run_ggproto_without_ggplot2()
