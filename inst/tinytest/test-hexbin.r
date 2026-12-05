library(tinytest)
library(lwplot)

if (!requireNamespace("hexbin", quietly = TRUE)) exit_file("No 'hexbin' package")

scales <- list(
  x = list(dimension = function() c(0, 10)),
  y = list(dimension = function() c(0, 20))
)
expect_equal(lwplot:::hex_binwidth(10, scales), c(1, 2))
expect_equal(lwplot:::hex_bounds(c(0.2, 4.8), 1), c(-1e-6, 5 + 1e-6))

x <- rep(0:4, each = 5)
y <- rep(0:4, times = 5)
z <- x + y
summarised <- lwplot:::hexBinSummarise(x, y, z, c(1, 1))
expect_identical(names(summarised), c("x", "y", "value"))
expect_true(nrow(summarised) > 0)
expect_true(all(is.finite(summarised$x)))
expect_true(all(is.finite(summarised$y)))
expect_true(all(is.finite(summarised$value)))
expect_true(all(summarised$value >= min(z)))
expect_true(all(summarised$value <= max(z)))
summarised_sum <- lwplot:::hexBinSummarise(x, y, z, c(1, 1),
  fun = sum, fun.args = list(na.rm = TRUE))
expect_true(all(summarised_sum$value >= summarised$value))

hex <- lwplot:::hexGrob(c(0, 1, 2), c(0, 1, 0), colour = "black", fill = "red")
expect_inherits(hex, "polygon")
expect_equal(length(hex$x), 18)
expect_equal(length(hex$y), 18)
expect_equal(hex$id.lengths, rep(6, 3))
expect_identical(hex$gp$col, "black")
expect_identical(hex$gp$fill, "red")

plot <- ggplot(data.frame(x = x, y = y), aes(x, y)) + geom_hex(bins = 3)
built <- layer_data(plot)
expect_true(all(c("x", "y", "value", "fill") %in% names(built)))
expect_true(all(built$value >= 0))
grob <- layer_grob(plot)[[1]]
expect_inherits(grob, "gTree")
expect_true(grepl("geom_hex", grob$name))
expect_error(layer_grob(plot + coord_polar())[[1]], "only works with Cartesian")
