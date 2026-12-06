library(tinytest)
library(lwplot)

df <- data.frame(
  id = c("a", "b"), x = 1:2, y = c(3, 4), flag = c(TRUE, FALSE),
  group = factor(c("u", "v")), stringsAsFactors = FALSE
)
automatic <- dtmelt(df)
expect_identical(names(automatic), c("id", "group", "variable", "value"))
expect_equal(nrow(automatic), 6)
expect_identical(levels(automatic$variable), c("x", "y", "flag"))
expect_identical(automatic$id, rep(c("a", "b"), 3))
expect_identical(automatic$group, factor(rep(c("u", "v"), 3), levels = c("u", "v")))
expect_equal(automatic$value, c(1, 2, 3, 4, 1, 0))

by_id <- dtmelt(df, id.vars = "id")
expect_equal(nrow(by_id), 8)
expect_identical(levels(by_id$variable), c("x", "y", "flag", "group"))
expect_identical(by_id$value[7:8], c("u", "v"))
expect_identical(rownames(by_id), as.character(seq_len(nrow(by_id))))

by_measure <- dtmelt(df, measure.vars = c(2, 3))
expect_identical(names(by_measure), c("id", "flag", "group", "variable", "value"))
expect_equal(nrow(by_measure), 4)
expect_identical(levels(by_measure$variable), c("x", "y"))
expect_equal(by_measure$value, 1:4)

character_variable <- dtmelt(df, id.vars = "id", measure.vars = c("x", "y"),
  variable.factor = FALSE, value.name = "score")
expect_identical(names(character_variable), c("id", "variable", "score"))
expect_identical(character_variable$variable, c("x", "x", "y", "y"))
expect_equal(character_variable$score, 1:4)

factor_value <- dtmelt(df, id.vars = "id", measure.vars = "group", value.factor = TRUE)
expect_true(is.factor(factor_value$value))
expect_identical(levels(factor_value$value), c("u", "v"))
character_value <- dtmelt(df, id.vars = "id", measure.vars = "group")
expect_identical(character_value$value, c("u", "v"))

missing <- data.frame(id = c("a", "b"), x = c(1, NA), y = c(NA, 2), z = c(5, 6))
removed <- dtmelt(missing, id.vars = "id", measure.vars = c("x", "y"), na.rm = TRUE)
expect_equal(nrow(removed), 2)
expect_equal(removed$value, c(1, 2))
expect_identical(rownames(removed), c("1", "2"))

wide <- data.frame(id = c("a", "b"), x1 = 1:2, x2 = 3:4, y1 = 5:6, y2 = 7:8)
multiple <- dtmelt(wide, measure.vars = list(c("x1", "x2"), c("y1", "y2")))
expect_identical(names(multiple), c("id", "variable", "value1", "value2"))
expect_identical(levels(multiple$variable), c("1", "2"))
expect_equal(multiple$value1, c(1, 2, 3, 4))
expect_equal(multiple$value2, c(5, 6, 7, 8))

single_group <- dtmelt(wide, id.vars = "id", measure.vars = list(c("x1", "x2")))
expect_identical(names(single_group), c("id", "variable", "value"))
expect_equal(single_group$value, 1:4)
numeric_group <- dtmelt(wide, id.vars = "id",
  measure.vars = list(c(2, 3), c(4, 5)), variable.factor = FALSE)
expect_identical(numeric_group$variable, c(1L, 1L, 2L, 2L))
expect_equal(numeric_group$value1, 1:4)
expect_equal(numeric_group$value2, 5:8)
custom_names <- dtmelt(wide, id.vars = "id",
  measure.vars = list(c("x1", "x2"), c("y1", "y2")), value.name = c("first", "second"))
expect_identical(names(custom_names), c("id", "variable", "first", "second"))

expect_error(dtmelt(wide, measure.vars = list("x1", c("y1", "y2"))),
  "same length")
expect_error(dtmelt(wide, measure.vars = list(c("x1", "x2"), c("y1", "y2")),
  value.name = c("one", "two", "three")), "must match measure.vars")

multiple_missing <- dtmelt(data.frame(id = "a", x1 = NA_real_, x2 = 1, y1 = 2, y2 = 3),
  id.vars = "id", measure.vars = list(c("x1", "x2"), c("y1", "y2")), na.rm = TRUE)
expect_equal(nrow(multiple_missing), 1)
expect_equal(multiple_missing$value1, 1)
expect_equal(multiple_missing$value2, 3)

matrix_input <- dtmelt(matrix(1:4, nrow = 2,
  dimnames = list(NULL, c("x", "y"))))
expect_identical(names(matrix_input), c("variable", "value"))
expect_equal(nrow(matrix_input), 4)
expect_identical(levels(matrix_input$variable), c("x", "y"))
expect_equal(matrix_input$value, 1:4)

expect_equal(dtouter(2), data.frame(
  X1 = c(1, 2, 1, 2), X2 = c(1, 1, 2, 2), value = c(1, 4, 1, 4)
))
