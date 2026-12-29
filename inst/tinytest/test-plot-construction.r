library(tinytest)
library(lwplot)

isWindows <- Sys.info()[["sysname"]] == "Windows"

plot_construction <- ggplot(data.frame(x = 1:2, y = 1:2), aes(x, y))
expect_identical(lwplot:::add_ggplot(plot_construction, NULL, "NULL"), plot_construction)
plot_from_list <- lwplot:::add_ggplot(
  plot_construction,
  list(geom_point(), labs(title = "List")),
  "components"
)
expect_inherits(plot_from_list, "lwplot")
expect_identical(length(plot_from_list$layers), 1L)
expect_identical(plot_from_list$labels$title, "List")
expect_error(
  lwplot:::add_ggplot(plot_construction, structure(1, class = "unknown"), "mystery"),
  "Don't know how to add mystery to a plot",
  fixed = TRUE
)

if (requireNamespace("ggplot2", quietly = TRUE)) {
  plus <- lwplot:::ggplot2_plus_method()
  expect_true(is.function(plus))
  expect_identical(environmentName(environment(plus)), "ggplot2")

  foreign_plot <- ggplot2::ggplot(
    data.frame(x = 1:2, y = 1:2),
    ggplot2::aes(x, y)
  )
  fallback <- lwplot:::`+.lwplot`(foreign_plot, ggplot2::labs(title = "Fallback"))
  expect_inherits(fallback, "ggplot2::ggplot")
  expect_identical(fallback$labels$title, "Fallback")
  expect_error(
    lwplot:::`+.lwplot`(foreign_plot, theme()),
    "Cannot combine lwplot and ggplot2 themes",
    fixed = TRUE
  )
  expect_error(
    lwplot:::`+.lwplot`(foreign_plot, ggproto()),
    "Cannot combine ggplot2 and lwplot plot components",
    fixed = TRUE
  )
}

run_plot_without_ggplot2 <- function() {
  script <- tempfile(fileext = ".R")
  on.exit(unlink(script), add = TRUE)
  writeLines(c(
    "library(lwplot)",
    "stopifnot(!isNamespaceLoaded('ggplot2'))",
    "stopifnot(is.null(lwplot:::ggplot2_plus_method()))",
    "e1 <- structure(list(), class = 'other')",
    "e2 <- structure(list(), class = 'unknown')",
    "result <- tryCatch(lwplot:::`+.lwplot`(e1, e2), error = function(e) e)",
    "stopifnot(inherits(result, 'error'))",
    "stopifnot(identical(conditionMessage(result), \"Don't know how to add e2 to this object\"))"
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
if (!isWindows) run_plot_without_ggplot2()
