library(tinytest)
library(lwplot)

rect_inherit <- element_rect(inherit.blank = FALSE)
expect_identical(attr(rect_inherit, "inherit.blank", exact = TRUE), FALSE)
line_inherit <- element_line(inherit.blank = TRUE)
expect_identical(attr(line_inherit, "inherit.blank", exact = TRUE), TRUE)
expect_null(attr(element_rect(), "inherit.blank", exact = TRUE))

unknown_element <- structure(list(), class = c("element", "element"))
expect_null(lwplot:::normalize_element(unknown_element))
expect_error(lwplot:::lwplot_element_grob.default(list()),
  "Unknown theme element class")

if (!isNamespaceLoaded("ggplot2")) {
  expect_null(lwplot:::ggplot2_helper("theme"))
  unit <- grid::unit(2, "pt")
  expect_identical(lwplot:::as_ggplot2_unit(unit, margin = TRUE),
    lwplot:::normalize_unit(unit))
  expect_null(lwplot:::as_ggplot2_element(element_blank()))
  expect_null(lwplot:::as_ggplot2_element(element_line()))
}

expect_null(lwplot:::as_ggplot2_element(NULL))
expect_identical(lwplot:::as_ggplot2_element(42), 42)
expect_null(lwplot:::as_ggplot2_element(unknown_element))
foreign_unknown <- structure(list(),
  class = c("ggplot2::element", "element", "element"))
expect_null(lwplot:::as_ggplot2_element(foreign_unknown))
expect_identical(lwplot:::theme_unit_value(theme(), c("plot.margin", "legend.margin")),
  grid::unit(0, "pt"))

if (requireNamespace("ggplot2", quietly = TRUE)) {
  expect_null(lwplot:::ggplot2_helper("not_a_real_export"))
  expect_error(lwplot:::lwplot_element_grob_foreign(unknown_element),
    "Cannot convert this theme element for ggplot2")

  foreign_text <- ggplot2::element_text(colour = "blue", inherit.blank = FALSE)
  normalized_text <- lwplot:::normalize_element(foreign_text)
  expect_inherits(normalized_text, "lwplot_element_text")
  expect_identical(normalized_text$colour, "blue")
  expect_false(lwplot:::element_inherit_blank(normalized_text))
  expect_inherits(lwplot:::normalize_element(ggplot2::element_blank()),
    "lwplot_element_blank")

  unit <- grid::unit(2, "pt")
  unit_four <- grid::unit(c(1, 2, 3, 4), "pt")
  expect_identical(lwplot:::as_ggplot2_unit(unit),
    lwplot:::normalize_unit(unit))
  margin_one <- lwplot:::as_ggplot2_unit(unit, margin = TRUE)
  expect_true(grid::is.unit(margin_one))
  expect_equal(as.numeric(margin_one), rep(2, 4))
  margin_four <- lwplot:::as_ggplot2_unit(unit_four, margin = TRUE)
  expect_equal(as.numeric(margin_four), c(1, 2, 3, 4))
  unit_two <- grid::unit(c(1, 2), "pt")
  expect_identical(lwplot:::as_ggplot2_unit(unit_two, margin = TRUE),
    lwplot:::normalize_unit(unit_two))

  converted_unit <- lwplot:::as_ggplot2_element(unit_four)
  expect_true(grid::is.unit(converted_unit))
  expect_equal(as.numeric(converted_unit), c(1, 2, 3, 4))
  converted_blank <- lwplot:::as_ggplot2_element(element_blank())
  expect_inherits(converted_blank, "element_blank")
  converted_line <- lwplot:::as_ggplot2_element(
    element_line(colour = "red", size = 2, inherit.blank = FALSE))
  expect_inherits(converted_line, "element_line")
  expect_identical(converted_line$colour, "red")
  expect_identical(converted_line$linewidth, 2)
  expect_false(lwplot:::element_inherit_blank(converted_line))
  converted_rect <- lwplot:::as_ggplot2_element(
    element_rect(fill = "white", size = 2, inherit.blank = TRUE))
  expect_inherits(converted_rect, "element_rect")
  expect_identical(converted_rect$fill, "white")
  expect_true(lwplot:::element_inherit_blank(converted_rect))
  converted_text <- lwplot:::as_ggplot2_element(
    element_text(colour = "blue", margin = unit, inherit.blank = FALSE))
  expect_inherits(converted_text, "element_text")
  expect_equal(as.numeric(converted_text$margin), rep(2, 4))
  expect_false(lwplot:::element_inherit_blank(converted_text))
}
