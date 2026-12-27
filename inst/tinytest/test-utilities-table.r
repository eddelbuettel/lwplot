library(tinytest)
library(lwplot)

null_a <- grid::unit(1, "null")
null_b <- grid::unit(2, "null")
if (is.numeric(attr(null_a, "unit"))) {
  attr(null_a, "unit") <- "null"
  attr(null_b, "unit") <- "null"
}
null_layout <- data.frame(type = c("a", "b"), id = c(1L, 1L))
expect_equal(
  lwplot:::compute_grob_dimensions(null_layout, list(a = null_a, b = null_b)),
  grid::unit(2, "null"))

mixed_layout <- data.frame(type = c("raw", "unit"), id = c(1L, 1L))
expect_equal(
  lwplot:::compute_grob_dimensions(
    mixed_layout, list(raw = 2, unit = grid::unit(3, "cm"))),
  grid::unit(3, "cm"))
expect_equal(
  lwplot:::compute_grob_dimensions(
    mixed_layout, list(raw = 4, unit = grid::unit(3, "cm"))),
  grid::unit(4, "cm"))
