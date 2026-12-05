library(tinytest)
library(lwplot)

expect_equal(lwplot:::breaks(0:10, "width", nbins = 5), seq(0, 10, length.out = 6))
expect_equal(lwplot:::breaks(0:10, "width", binwidth = 2), seq(0, 10, by = 2))
expect_equal(lwplot:::breaks(0:10, "numbers", nbins = 2),
  stats::quantile(0:10, probs = seq(0, 1, length.out = 3), na.rm = TRUE))
expect_equal(lwplot:::breaks(0:10, "numbers", binwidth = 0.25),
  stats::quantile(0:10, probs = seq(0, 1, by = 0.25), na.rm = TRUE))
expect_error(lwplot:::breaks(0:10, "width"), "exactly one")
expect_error(lwplot:::breaks(0:10, "width", nbins = 2, binwidth = 1), "exactly one")

interval <- cut_interval(0:10, n = 5)
expect_inherits(interval, "factor")
expect_equal(nlevels(interval), 5)
expect_equal(as.integer(table(interval)), c(3L, 2L, 2L, 2L, 2L))
expect_equal(nlevels(cut_interval(0:10, length = 2)), 5)

number <- cut_number(0:10, n = 2)
expect_inherits(number, "factor")
expect_equal(nlevels(number), 2)
expect_equal(as.integer(table(number)), c(6L, 5L))
expect_error(cut_number(rep(1, 10), n = 2), "Insufficient data values")

expect_equal(nlevels(cut_width(c(0.1, 0.9, 1.1), width = 1)), 2)
expect_equal(nlevels(cut_width(c(0.1, 0.9, 1.1), width = 1, center = 0)), 2)
expect_equal(nlevels(cut_width(c(0.1, 0.9, 1.1), width = 1, boundary = 0)), 2)
expect_error(cut_width(1:3, 1, center = 0, boundary = 0), "Only one")
expect_equal(as.integer(cut_width(0:2, 1, boundary = 0, closed = "right")), c(1L, 1L, 2L))
expect_equal(as.integer(cut_width(0:2, 1, boundary = 0, closed = "left")), c(1L, 2L, 2L))
expect_equal(lwplot:::find_origin(c(0.1, 2), 1, 0.5), -0.5)
