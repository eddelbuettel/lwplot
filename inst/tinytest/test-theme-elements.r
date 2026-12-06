library(tinytest)
library(lwplot)

rect <- element_rect(color = "red")
expect_identical(rect$colour, "red")
line <- element_line(color = "blue")
expect_identical(line$colour, "blue")
text <- element_text(color = "green")
expect_identical(text$colour, "green")
rect_output <- capture.output(print(rect))
expect_true(any(grepl("element_rect|List of", rect_output)))
rel_output <- capture.output(print(rel(2.5)))
expect_true(any(grepl("2.5 *", rel_output, fixed = TRUE)))

expect_message(missing <- lwplot:::element_render(theme_grey(), "not.an.element"),
  "Theme element not.an.element missing")
expect_true(lwplot:::is.zero(missing))
expect_error(element_grob(element_text(angle = NULL), label = "x"),
  "requires non-NULL value for 'angle'")
expect_identical(lwplot:::el_def("element_text", "text", "description"),
  list(class = "element_text", inherit = "text", description = "description"))

expect_error(lwplot:::validate_element(1, "not.a.theme"), "not a valid theme element name")
expect_error(lwplot:::validate_element(TRUE, "legend.position"),
  "must be a string or numeric vector")
expect_error(lwplot:::validate_element(rep("x", 4), "plot.margin"),
  "must be a unit vector of length 4")
expect_error(lwplot:::validate_element(element_line(), "axis.text.x"),
  "must be a element_text object")
