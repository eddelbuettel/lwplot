library(tinytest)
library(lwplot)

s3_keys <- function(ns) {
  info <- getNamespaceInfo(ns, "S3methods")
  if (!is.matrix(info) || ncol(info) < 2L) return(character())
  paste(info[, 1L], info[, 2L], sep = "\r")
}

expect_mixed_error <- function(expr) {
  warning <- NULL
  result <- tryCatch(
    withCallingHandlers(expr, warning = function(w) {
      warning <<- conditionMessage(w)
      invokeRestart("muffleWarning")
    }),
    error = function(e) e
  )
  expect_true(
    inherits(result, "error") &&
      grepl("Cannot combine", conditionMessage(result), fixed = TRUE)
  )
  expect_identical(warning, NULL)
}

lwplot_keys <- s3_keys(asNamespace("lwplot"))
for (pkg in c("ggplot2", "gtable", "grid")) {
  if (requireNamespace(pkg, quietly = TRUE)) {
    expect_identical(length(intersect(lwplot_keys, s3_keys(asNamespace(pkg)))), 0L)
  }
}

if (requireNamespace("ggplot2", quietly = TRUE)) {
  foreign_plus <- getS3method("+", "gg", envir = asNamespace("ggplot2"))
  expect_true(grepl("ggplot2", environmentName(environment(foreign_plus)), fixed = TRUE))
}
if (requireNamespace("gtable", quietly = TRUE)) {
  foreign_subset <- getS3method("[", "gtable", envir = asNamespace("gtable"))
  expect_true(grepl("gtable", environmentName(environment(foreign_subset)), fixed = TRUE))
}

if (requireNamespace("ggplot2", quietly = TRUE) &&
    requireNamespace("S7", quietly = TRUE)) {
  d <- data.frame(x = 1:3, y = 1:3)
  native_plot <- lwplot::ggplot(d, lwplot::aes(x, y)) + lwplot::geom_point()
  foreign_plot <- ggplot2::ggplot(d, ggplot2::aes(x, y)) + ggplot2::geom_point()
  native_layer <- native_plot$layers[[1L]]
  foreign_layer <- foreign_plot$layers[[1L]]
  native_scale <- lwplot::scale_x_continuous()
  foreign_scale <- ggplot2::scale_x_continuous()
  native_coord <- lwplot::coord_cartesian()
  foreign_coord <- ggplot2::coord_cartesian()
  native_facet <- lwplot::facet_wrap(~x)
  foreign_facet <- ggplot2::facet_wrap(~x)
  native_guides <- lwplot::guides(x = "none")
  foreign_guides <- ggplot2::guides(x = "none")
  native_labels <- lwplot::labs(title = "x")
  foreign_labels <- ggplot2::labs(title = "x")
  native_aes <- lwplot::aes(x, y)
  foreign_aes <- ggplot2::aes(x, y)
  native_theme <- lwplot::theme(text = lwplot::element_text(colour = "red"))
  foreign_theme <- ggplot2::theme(text = ggplot2::element_text(colour = "blue"))

  mixed <- list(
    quote(native_plot + foreign_layer),
    quote(native_plot + foreign_scale),
    quote(native_plot + foreign_coord),
    quote(native_plot + foreign_facet),
    quote(native_plot + foreign_guides),
    quote(native_plot + foreign_labels),
    quote(native_plot + foreign_aes),
    quote(native_plot + foreign_theme),
    quote(foreign_plot + native_layer),
    quote(foreign_plot + native_scale),
    quote(foreign_plot + native_coord),
    quote(foreign_plot + native_facet),
    quote(foreign_plot + native_guides),
    quote(foreign_plot + native_labels),
    quote(foreign_plot + native_aes),
    quote(foreign_plot + native_theme),
    quote(native_theme + foreign_theme),
    quote(foreign_theme + native_theme)
  )
  for (expr in mixed) expect_mixed_error(eval(expr))

  expect_inherits(native_plot + native_theme, "lwplot")
  expect_inherits(native_plot + native_scale, "lwplot")
  expect_inherits(foreign_plot + foreign_theme, "ggplot2::ggplot")
  expect_inherits(foreign_plot + foreign_scale, "ggplot2::ggplot")
  expect_true(is.list(lwplot::ggplot_build(native_plot)))
  expect_inherits(lwplot::ggplot_gtable(lwplot::ggplot_build(native_plot)), "gtable")
  expect_inherits(ggplot2::ggplot_build(foreign_plot), "ggplot_built")
  expect_inherits(ggplot2::ggplotGrob(foreign_plot), "gtable")
}

if (requireNamespace("ggplot2", quietly = TRUE)) {
  native_elements <- list(
    lwplot::element_blank(), lwplot::element_line(),
    lwplot::element_rect(), lwplot::element_text(angle = 0)
  )
  foreign_elements <- list(
    ggplot2::element_blank(), ggplot2::element_line(),
    ggplot2::element_rect(), ggplot2::element_text(angle = 0)
  )
  for (i in seq_along(native_elements)) {
    args <- if (i == 4L) list(label = "x", x = 0.5, y = 0.5) else list()
    for (fun in list(lwplot::element_grob, ggplot2::element_grob)) {
      for (element in list(native_elements[[i]], foreign_elements[[i]])) {
        grob <- do.call(fun, c(list(element = element), args))
        expect_inherits(grob, "grob")
      }
    }
  }
}

if (requireNamespace("ggplot2", quietly = TRUE) &&
    requireNamespace("gtable", quietly = TRUE)) {
  run_load_order <- function(order) {
    script <- tempfile(fileext = ".R")
    on.exit(unlink(script), add = TRUE)
    writeLines(c(
      "args <- commandArgs(trailingOnly = TRUE)",
      "order <- args[[1L]]",
      "if (identical(order, 'ggplot2-first')) {",
      "  library(ggplot2); library(lwplot)",
      "} else {",
      "  library(lwplot); library(ggplot2)",
      "}",
      "d <- data.frame(x = 1:3, y = 1:3)",
      "np <- lwplot::ggplot(d, lwplot::aes(x, y)) + lwplot::geom_point()",
      "fp <- ggplot2::ggplot(d, ggplot2::aes(x, y)) + ggplot2::geom_point()",
      "nt <- lwplot::theme_grey()",
      "ft <- ggplot2::theme_grey()",
      "stopifnot(inherits(np, 'lwplot'), inherits(fp, 'ggplot2::ggplot'))",
      "stopifnot(is.list(lwplot::ggplot_build(np)))",
      "stopifnot(inherits(lwplot::ggplot_gtable(lwplot::ggplot_build(np)), 'gtable'))",
      "stopifnot(inherits(ggplot2::ggplot_build(fp), 'ggplot_built'))",
      "stopifnot(inherits(ggplot2::ggplotGrob(fp), 'gtable'))",
      "stopifnot(inherits(np + lwplot::scale_x_continuous(), 'lwplot'))",
      "stopifnot(inherits(np + nt, 'lwplot'))",
      "stopifnot(inherits(fp + ggplot2::scale_x_continuous(), 'ggplot2::ggplot'))",
      "stopifnot(inherits(fp + ft, 'ggplot2::ggplot'))",
      "if (requireNamespace('S7', quietly = TRUE)) {",
      "  assert_mixed <- function(expr) {",
      "    warned <- FALSE",
      "    result <- tryCatch(withCallingHandlers(expr, warning = function(w) {",
      "      warned <<- TRUE",
      "      invokeRestart('muffleWarning')",
      "    }), error = function(e) e)",
      "    stopifnot(inherits(result, 'error'))",
      "    stopifnot(grepl('Cannot combine', conditionMessage(result), fixed = TRUE))",
      "    stopifnot(!warned)",
      "  }",
      "  assert_mixed(np + ggplot2::geom_point())",
      "  assert_mixed(np + ggplot2::scale_x_continuous())",
      "  assert_mixed(np + ggplot2::coord_cartesian())",
      "  assert_mixed(np + ggplot2::facet_wrap(~x))",
      "  assert_mixed(np + ggplot2::guides(x = 'none'))",
      "  assert_mixed(np + ggplot2::labs(title = 'x'))",
      "  assert_mixed(np + ggplot2::aes(x, y))",
      "  assert_mixed(np + ft)",
      "  assert_mixed(fp + lwplot::geom_point())",
      "  assert_mixed(fp + lwplot::scale_x_continuous())",
      "  assert_mixed(fp + lwplot::coord_cartesian())",
      "  assert_mixed(fp + lwplot::facet_wrap(~x))",
      "  assert_mixed(fp + lwplot::guides(x = 'none'))",
      "  assert_mixed(fp + lwplot::labs(title = 'x'))",
      "  assert_mixed(fp + lwplot::aes(x, y))",
      "  assert_mixed(fp + nt)",
      "  assert_mixed(nt + ft)",
      "  assert_mixed(ft + nt)",
      "}",
      "native_elements <- list(",
      "  lwplot::element_blank(), lwplot::element_line(),",
      "  lwplot::element_rect(), lwplot::element_text(angle = 0)",
      ")",
      "foreign_elements <- list(",
      "  ggplot2::element_blank(), ggplot2::element_line(),",
      "  ggplot2::element_rect(), ggplot2::element_text(angle = 0)",
      ")",
      "for (i in seq_along(native_elements)) {",
      "  args <- if (i == 4L) list(label = 'x', x = 0.5, y = 0.5) else list()",
      "  for (fun in list(lwplot::element_grob, ggplot2::element_grob)) {",
      "    for (element in list(native_elements[[i]], foreign_elements[[i]])) {",
      "      grob <- do.call(fun, c(list(element = element), args))",
      "      stopifnot(inherits(grob, 'grob'))",
      "    }",
      "  }",
      "}",
      "detach('package:lwplot', unload = FALSE)",
      "unloadNamespace('lwplot')",
      "loadNamespace('lwplot')",
      "library(lwplot)",
      "stopifnot(inherits(ggplot2::element_grob(native_elements[[3L]]), 'grob'))",
      "stopifnot(inherits(lwplot::element_grob(foreign_elements[[3L]]), 'grob'))",
      "if (requireNamespace('S7', quietly = TRUE)) {",
      "  e <- tryCatch({np + ggplot2::scale_x_continuous(); NULL}, error = function(e) e)",
      "  stopifnot(inherits(e, 'error'), grepl('Cannot combine', conditionMessage(e), fixed = TRUE))",
      "}",
      "cat('OK\\n')"
    ), script)
    output <- system2(
      file.path(R.home("bin"), "Rscript"), c(script, order),
      env = paste0("R_LIBS=", paste(.libPaths(), collapse = .Platform$path.sep)),
      stdout = TRUE, stderr = TRUE
    )
    status <- attr(output, "status")
    if (is.null(status)) status <- 0L
    expect_identical(status, 0L)
    expect_identical(any(grepl("Overwriting method", output, fixed = TRUE)), FALSE)
  }
  run_load_order("ggplot2-first")
  run_load_order("lwplot-first")
}
