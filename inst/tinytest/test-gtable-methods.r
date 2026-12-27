library(tinytest)
library(lwplot)

methods_table <- lwplot:::gtable(
  widths = grid::unit(c(1, 2), "cm"),
  heights = grid::unit(c(3, 4), "cm"),
  name = "methods",
  rownames = c("r1", "r2"),
  colnames = c("c1", "c2"))
methods_table <- lwplot:::gtable_add_grob(
  methods_table,
  list(grid::rectGrob(name = "rect"), grid::textGrob("label", name = "text")),
  t = c(1, 2), l = c(2, 1), z = c(2, 1),
  name = c("first", "second"))

expect_identical(length(methods_table), 2L)
expect_identical(dim(methods_table), c(2L, 2L))

empty_table <- lwplot:::gtable(name = "empty")
empty_output <- capture.output(empty_result <- print(empty_table))
expect_identical(empty_result, empty_table)
expect_true(any(grepl("TableGrob", empty_output, fixed = TRUE)))
expect_true(any(grepl("0 grobs", empty_output, fixed = TRUE)))

table_output <- capture.output(print(methods_table))
expect_true(any(grepl("first", table_output, fixed = TRUE)))
expect_true(any(grepl("second", table_output, fixed = TRUE)))
sorted_output <- capture.output(sorted_result <- print(methods_table, zsort = TRUE))
expect_identical(sorted_result, methods_table)
expect_true(any(grepl("cells", sorted_output, fixed = TRUE)))

transposed <- t(methods_table)
expect_identical(transposed$widths, methods_table$heights)
expect_identical(transposed$heights, methods_table$widths)
expect_equal(transposed$layout$t, methods_table$layout$l)
expect_equal(transposed$layout$r, methods_table$layout$b)
expect_equal(transposed$layout$b, methods_table$layout$r)
expect_equal(transposed$layout$l, methods_table$layout$t)

grDevices::pdf(NULL)
on.exit(grDevices::dev.off(), add = TRUE)
expect_identical(plot(methods_table), NULL)
expect_identical(plot(methods_table, bg = "grey90", grill = "grey50"), NULL)

expect_identical(lwplot:::as.gtable.lwplot_gtable(methods_table), methods_table)

expect_equal(
  lwplot:::compare_unit_rows(grid::unit(1, "cm"), grid::unit(2, "cm"), pmin),
  grid::unit(1, "cm"))
expect_error(
  lwplot:::compare_unit_rows(list(grid::unit(1, "cm")), grid::unit(2, "cm"), pmin),
  "unit")

cbind_left <- lwplot:::gtable(
  widths = grid::unit(1, "cm"), heights = grid::unit(c(1, 2), "cm"),
  name = "cbind_left")
cbind_left <- lwplot:::gtable_add_grob(
  cbind_left, grid::rectGrob(), t = 1, l = 1, z = 1, name = "left")
cbind_right <- lwplot:::gtable(
  widths = grid::unit(2, "cm"), heights = grid::unit(c(3, 4), "cm"),
  name = "cbind_right")
cbind_right <- lwplot:::gtable_add_grob(
  cbind_right, grid::rectGrob(), t = 1, l = 1, z = 1, name = "right")
cbind_last <- lwplot:::cbind_gtable(cbind_left, cbind_right, size = "last")
expect_identical(cbind_last$heights, cbind_right$heights)
expect_equal(cbind_last$widths, grid::unit.c(cbind_left$widths, cbind_right$widths))
expect_equal(cbind_last$layout$l, c(1, 2))
expect_equal(cbind_last$layout$name, c("left", "right"))
empty_columns <- lwplot:::gtable(widths = list(), heights = cbind_left$heights)
expect_identical(lwplot:::cbind_gtable(empty_columns, cbind_right), cbind_right)
expect_identical(lwplot:::cbind_gtable(cbind_left, empty_columns), cbind_left)

rbind_top <- lwplot:::gtable(
  widths = grid::unit(c(1, 2), "cm"), heights = grid::unit(1, "cm"),
  name = "rbind_top")
rbind_top <- lwplot:::gtable_add_grob(
  rbind_top, grid::rectGrob(), t = 1, l = 1, z = 1, name = "top")
rbind_bottom <- lwplot:::gtable(
  widths = grid::unit(c(3, 4), "cm"), heights = grid::unit(2, "cm"),
  name = "rbind_bottom")
rbind_bottom <- lwplot:::gtable_add_grob(
  rbind_bottom, grid::rectGrob(), t = 1, l = 2, z = 1, name = "bottom")
rbind_last <- lwplot:::rbind_gtable(rbind_top, rbind_bottom, size = "last")
expect_identical(rbind_last$widths, rbind_bottom$widths)
expect_equal(rbind_last$heights, grid::unit.c(rbind_top$heights, rbind_bottom$heights))
expect_equal(rbind_last$layout$t, c(1, 2))
empty_rows <- lwplot:::gtable(widths = rbind_top$widths, heights = list())
expect_identical(lwplot:::rbind_gtable(empty_rows, rbind_bottom), rbind_bottom)
empty_result <- lwplot:::rbind_gtable(rbind_top, empty_rows)
expect_equal(empty_result$name, rbind_top$name)
expect_equal(dim(empty_result), dim(rbind_top))
expect_equal(length(empty_result), length(rbind_top))
