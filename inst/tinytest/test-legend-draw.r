library(tinytest)
library(lwplot)

key <- data.frame(
  shape = 16, colour = "red", fill = "blue", alpha = 0.5,
  size = 2, stroke = 1, linetype = "solid", angle = 30,
  family = "serif", fontface = 2
)
params <- list(arrow = grid::arrow(length = grid::unit(0.1, "inches")), se = TRUE)
size <- c(10, 12)

point <- draw_key_point(key, params, size)
expect_inherits(point, "points")
expect_equal(point$pch, key$shape)
expect_identical(point$gp$col, alpha(key$colour, key$alpha))
expect_identical(point$gp$fill, alpha(key$fill, key$alpha))

abline <- draw_key_abline(key, params, size)
expect_inherits(abline, "segments")
expect_identical(abline$gp$col, alpha(key$colour, key$alpha))
expect_identical(abline$gp$lty, key$linetype)

rect <- draw_key_rect(key, params, size)
expect_inherits(rect, "rect")
expect_identical(rect$gp$fill, alpha(key$fill, key$alpha))
expect_identical(rect$gp$lty, key$linetype)

polygon <- draw_key_polygon(key, params, size)
expect_inherits(polygon, "rect")
expect_identical(polygon$gp$col, key$colour)
expect_identical(polygon$gp$fill, alpha(key$fill, key$alpha))
expect_identical(polygon$gp$linejoin, "mitre")

expect_true(lwplot:::is.zero(draw_key_blank(key, params, size)))

boxplot <- draw_key_boxplot(key, params, size)
expect_inherits(boxplot, "gTree")
expect_equal(length(boxplot$children), 4)
expect_identical(boxplot$gp$fill, alpha(key$fill, key$alpha))

crossbar <- draw_key_crossbar(key, params, size)
expect_inherits(crossbar, "gTree")
expect_equal(length(crossbar$children), 2)
expect_identical(crossbar$gp$col, key$colour)

path <- draw_key_path(key, params, size)
expect_inherits(path, "segments")
expect_identical(path$arrow, params$arrow)
expect_identical(path$gp$col, alpha(key$colour, key$alpha))

vpath <- draw_key_vpath(key, params, size)
expect_inherits(vpath, "segments")
expect_identical(vpath$arrow, params$arrow)
expect_identical(vpath$gp$lty, key$linetype)

dotplot <- draw_key_dotplot(key, params, size)
expect_inherits(dotplot, "points")
expect_equal(dotplot$pch, 21)
expect_identical(dotplot$gp$fill, alpha(key$fill, key$alpha))

pointrange <- draw_key_pointrange(key, params, size)
expect_inherits(pointrange, "gTree")
expect_equal(length(pointrange$children), 2)
expect_inherits(pointrange$children[[2]], "points")

smooth <- draw_key_smooth(key, params, size)
expect_inherits(smooth, "gTree")
expect_equal(length(smooth$children), 2)
expect_inherits(smooth$children[[1]], "rect")
expect_inherits(smooth$children[[2]], "segments")
expect_inherits(draw_key_smooth(key, list(se = FALSE), size), "gTree")

text <- draw_key_text(key, params, size)
expect_inherits(text, "text")
expect_identical(text$label, "a")
expect_identical(text$rot, key$angle)
expect_identical(text$gp$fontfamily, key$family)
expect_equal(text$gp$font, key$fontface)

label <- draw_key_label(key, params, size)
expect_inherits(label, "gTree")
expect_equal(length(label$children), 2)
expect_inherits(label$children[[1]], "rect")
expect_inherits(label$children[[2]], "text")

vline <- draw_key_vline(key, params, size)
expect_inherits(vline, "segments")
expect_identical(vline$gp$col, alpha(key$colour, key$alpha))
expect_identical(vline$gp$lineend, "butt")
