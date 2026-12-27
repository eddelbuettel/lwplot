library(tinytest)
library(lwplot)

d1 <- data.frame(a = 1:2, b = 1:2)
d2 <- data.frame(a = 3)
vars <- lwplot:::as_quoted(c("a", "b"))
with_missing <- lwplot:::layout_base(list(d1, d2), vars = vars, drop = TRUE)
expect_equal(nrow(with_missing), 8L)
without_drop <- lwplot:::layout_base(list(d1, d2), vars = vars, drop = FALSE)
expect_true(nrow(without_drop) >= nrow(with_missing))
expect_error(
  lwplot:::layout_base(list(d2, data.frame(b = 4)), vars = vars),
  "At least one layer"
)
vertical <- lwplot:::layout_wrap(list(d1), lwplot:::as_quoted("a"), ncol = 1, dir = "v")
expect_equal(vertical$ROW, c(1L, 1L))
expect_equal(vertical$COL, c(1L, 2L))
wrapped <- lwplot::facet_wrap(~a, dir = "v", nrow = 1, ncol = 2)
expect_equal(wrapped$nrow, 2)
expect_equal(wrapped$ncol, 1)
gridded <- lwplot::facet_grid(list("a", "b"))
expect_equal(length(gridded$rows), 1L)
expect_equal(length(gridded$cols), 1L)
