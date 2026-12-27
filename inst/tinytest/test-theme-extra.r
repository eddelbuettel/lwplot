library(tinytest)
library(lwplot)

root_line <- element_line(colour = "black", size = 1, linetype = 1, lineend = "butt")
root_line["linewidth"] <- list(NULL)
root_theme <- theme(line = root_line)
expect_identical(calc_element("line", root_theme), root_line)

child <- element_text(colour = "red", inherit.blank = FALSE)
expect_identical(lwplot:::combine_elements(child, element_blank()), child)
blank <- element_blank()
expect_identical(lwplot:::combine_elements(blank, element_text()), blank)
expect_identical(lwplot:::combine_elements(rel(2), rel(3)), rel(6))
expect_identical(lwplot:::combine_elements(rel(2), 3), 6)

expect_error(lwplot:::as_lwplot_theme(1), "must be a theme object")
expect_identical(lwplot:::as_ggplot2_theme(1), 1)

if (!isNamespaceLoaded("ggplot2")) {
  expect_null(lwplot:::as_ggplot2_theme(theme(text = element_text())))
}

if (requireNamespace("ggplot2", quietly = TRUE)) {
  foreign_theme <- ggplot2::theme(
    text = ggplot2::element_text(colour = "red"))
  attr(foreign_theme, "validate") <- NULL
  normalized_theme <- lwplot:::normalize_theme(foreign_theme)
  expect_inherits(normalized_theme, "lwplot_theme")
  expect_true(attr(normalized_theme, "validate"))
  expect_identical(normalized_theme$text$colour, "red")

  native_theme <- theme(
    panel.spacing = grid::unit(3, "pt"),
    plot.margin = grid::unit(2, "pt")
  )
  converted_theme <- lwplot:::as_ggplot2_theme(native_theme)
  expect_true("panel.spacing" %in% names(converted_theme))
  expect_false("panel.margin" %in% names(converted_theme))
  expect_true(grid::is.unit(converted_theme$panel.spacing))
  expect_equal(as.numeric(converted_theme$panel.spacing), 3)
  expect_true(grid::is.unit(converted_theme$plot.margin))
  expect_equal(as.numeric(converted_theme$plot.margin), rep(2, 4))
  expect_true(inherits(converted_theme$plot.margin, "margin") ||
    inherits(converted_theme$plot.margin, "ggplot2::margin"))

  attr(native_theme, "validate") <- NULL
  converted_default <- lwplot:::as_ggplot2_theme(native_theme)
  expect_true(attr(converted_default, "validate"))

  skipped_theme <- theme(validate = FALSE)
  skipped_theme$foo <- structure(list(), class = c("element", "element"))
  converted_skipped <- lwplot:::as_ggplot2_theme(skipped_theme)
  expect_false("foo" %in% names(converted_skipped))
}
