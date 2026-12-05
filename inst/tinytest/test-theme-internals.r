library(tinytest)
library(lwplot)

expect_warning(deprecated <- theme(axis.ticks.margin = grid::unit(1, "pt")),
  "axis.ticks.margin.*deprecated")
expect_null(deprecated$axis.ticks.margin)

local({
  old <- theme_get()
  on.exit(theme_set(old), add = TRUE)
  previous <- theme_set(theme_minimal())
  expect_identical(previous, old)
  expect_identical(theme_get(), theme_minimal())
  expect_warning(theme_set(theme(text = element_text())), "missing the following elements")

  theme_set(theme_minimal())
  family_before <- theme_get()$text$family
  theme_update(text = element_text(colour = "red"))
  expect_identical(theme_get()$text$colour, "red")
  expect_identical(theme_get()$text$family, family_before)
  theme_replace(axis.text.x = element_text(colour = "blue"))
  expect_identical(theme_get()$axis.text.x$colour, "blue")
  expect_null(theme_get()$axis.text.x$family)
})

expect_error(theme_grey() %+replace% 1, "requires two theme objects")
expect_error(1 %+replace% theme_grey(), "requires two theme objects")
printed <- capture.output(print(theme(text = element_text())))
expect_true(length(printed) > 0)
expect_true(any(grepl("element_text|List of", printed)))

expect_message(root <- calc_element("text", theme_grey(), verbose = TRUE),
  "nothing \\(top level\\)")
expect_inherits(root, "element_text")
expect_message(blank <- calc_element("axis.line.x", theme_grey(), verbose = TRUE),
  "element_blank")
expect_inherits(blank, "element_blank")
expect_message(calc_element("axis.text.x", theme_grey(), verbose = TRUE), "axis.text")
wrong_class <- theme_grey()
wrong_class$axis.text.x <- element_line()
expect_error(calc_element("axis.text.x", wrong_class), "should have class")
null_property <- theme_grey()
null_property$text["family"] <- list(NULL)
expect_error(calc_element("text", null_property), "NULL property")

element <- element_text(colour = "red")
expect_identical(lwplot:::combine_elements(element, NULL), element)
expect_identical(lwplot:::combine_elements(NULL, element), element)
expect_identical(lwplot:::combine_elements(element, element_blank()), element_blank())
