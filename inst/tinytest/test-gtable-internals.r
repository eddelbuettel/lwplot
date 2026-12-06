library(tinytest)
library(lwplot)

vp <- grid::viewport(x = 0.1, y = 0.2, width = 0.3, height = 0.4,
  just = "left", gp = grid::gpar(col = "red"), xscale = c(0, 1),
  yscale = c(0, 1), angle = 0, clip = "on")
gt <- lwplot:::gtable(vp = vp)
expect_true(lwplot:::is.gtable(gt))
expect_true(inherits(gt$vp, "viewport"))
expect_identical(gt$vp$name, "layout")
expect_equal(gt$vp$x, vp$x)
expect_equal(gt$vp$y, vp$y)
expect_equal(gt$vp$width, vp$width)
expect_equal(gt$vp$height, vp$height)

expect_error(lwplot:::z_arrange_gtables(list(gt, gt), 1), "same length")
expect_error(lwplot:::gtable_add_grob(gt, list(1), t = 1, l = 1), "single grob or a list")
with_grob <- lwplot:::gtable_add_grob(gt, grid::rectGrob(), t = 1, l = 1, clip = FALSE)
expect_identical(with_grob$layout$clip, "off")
with_z <- lwplot:::gtable_add_grob(gt, grid::rectGrob(), t = 1, l = 1, z = 5)
ordered <- lwplot:::z_arrange_gtables(list(with_z, with_grob), c(2, 1))
expect_equal(length(ordered), 2)
expect_true(all(vapply(ordered, function(x) all(x$layout$z > 0), logical(1))))

three_by_three <- lwplot:::gtable(widths = grid::unit(rep(1, 3), "null"),
  heights = grid::unit(rep(1, 3), "null"))
expect_error(lwplot:::gtable_add_col_space(three_by_three, grid::unit(rep(1, 3), "mm")), "ncol - 1")
expect_error(lwplot:::gtable_add_row_space(three_by_three, grid::unit(rep(1, 3), "mm")), "nrow - 1")
spaced_cols <- lwplot:::gtable_row_spacer(grid::unit(c(1, 2), "cm"))
expect_equal(length(spaced_cols$widths), 2)
spaced_rows <- lwplot:::gtable_col_spacer(grid::unit(c(1, 2), "cm"))
expect_equal(length(spaced_rows$heights), 2)

grobs <- matrix(list(grid::rectGrob(), grid::rectGrob(), grid::rectGrob(), grid::rectGrob()), nrow = 2)
expect_error(lwplot:::gtable_matrix("bad", grobs, widths = grid::unit(1, "null"),
  heights = grid::unit(c(1, 1), "null")), "number of columns")
expect_error(lwplot:::gtable_matrix("bad", grobs, widths = grid::unit(c(1, 1), "null"),
  heights = grid::unit(1, "null")), "number of rows")
expect_error(lwplot:::gtable_matrix("bad", grobs, widths = grid::unit(c(1, 1), "null"),
  heights = grid::unit(c(1, 1), "null"), z = matrix(1, 1, 1)), "same dimensions")

x <- grid::unit(1, "cm")
y <- grid::unit(2, "cm")
expect_identical(lwplot:::compare_unit_rows(x, list(), pmin), x)
expect_identical(lwplot:::compare_unit_rows(list(), y, pmax), y)
expect_error(lwplot:::compare_unit_rows(list(x), list(y), sum), "comparison not supported")
expect_error(lwplot:::compare_unit_rows(x, grid::unit(1, "mm"), pmin), "different types")

left <- lwplot:::gtable_row("left", list(grid::rectGrob()), height = grid::unit(1, "cm"),
  widths = grid::unit(1, "cm"))
right <- lwplot:::gtable_row("right", list(grid::rectGrob()), height = grid::unit(2, "cm"),
  widths = grid::unit(1, "cm"))
different_rows <- lwplot:::gtable(widths = grid::unit(1, "cm"),
  heights = grid::unit(c(1, 1), "cm"))
expect_error(lwplot:::cbind_gtable(left, different_rows), "same number of rows")
different_cols <- lwplot:::gtable(widths = grid::unit(c(1, 1), "cm"),
  heights = grid::unit(1, "cm"))
expect_error(lwplot:::rbind_gtable(left, different_cols), "same number of columns")
empty_cols <- lwplot:::gtable(widths = list(), heights = left$heights)
expect_identical(lwplot:::cbind_gtable(empty_cols, left)$name, left$name)
expect_identical(lwplot:::cbind_gtable(left, empty_cols)$name, left$name)
empty_rows <- lwplot:::gtable(widths = left$widths, heights = list())
expect_identical(lwplot:::rbind_gtable(empty_rows, left)$name, left$name)
expect_identical(lwplot:::rbind_gtable(left, empty_rows)$name, left$name)
expect_equal(lwplot:::cbind_gtable(left, left, size = "first")$heights, left$heights)
expect_equal(lwplot:::cbind_gtable(left, left, size = "min")$heights, left$heights)
expect_equal(lwplot:::rbind_gtable(left, right, size = "last")$widths, right$widths)
expect_equal(lwplot:::rbind_gtable(left, right, size = "min")$widths, left$widths)

named <- lwplot:::gtable_matrix("named", grobs, widths = grid::unit(c(1, 1), "null"),
  heights = grid::unit(c(1, 1), "null"))
dimnames(named) <- list(c("r1", "r2"), c("c1", "c2"))
expect_identical(dimnames(named), list(c("r1", "r2"), c("c1", "c2")))
expect_error(dimnames(named) <- list(c("r", "r"), c("c1", "c2")), "rownames must be distinct")
expect_error(dimnames(named) <- list(c("r1", "r2"), c("c", "c")), "colnames must be distinct")
expect_error(named[c(2, 1), ], "increasing sequences")
subset <- named[c(1, NA, 2), c(1, NA, 2)]
expect_equal(dim(subset), c(3, 3))
expect_equal(length(subset$heights), 3)
expect_equal(length(subset$widths), 3)
