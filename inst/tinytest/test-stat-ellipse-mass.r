library(tinytest)
library(lwplot)

if (!requireNamespace("MASS", quietly = TRUE)) exit_file("No 'MASS' package")

d <- data.frame(
  x = c(-1, 1, -1, 1, 0),
  y = c(-1, -1, 1, 1, 0)
)
ellipse <- lwplot:::calculate_ellipse(d, c("x", "y"), type = "t",
  level = 0.95, segments = 16)
expect_identical(dim(ellipse), c(17L, 2L))
expect_identical(names(ellipse), c("x", "y"))
expect_true(all(is.finite(as.matrix(ellipse))))
expect_equal(as.numeric(ellipse[1, ]), as.numeric(ellipse[17, ]))
expect_equal(colMeans(ellipse[-17, ]), colMeans(d), tolerance = 1e-6)

plot <- ggplot(d, aes(x, y)) + stat_ellipse(type = "t", segments = 16)
built <- layer_data(plot)
expect_equal(nrow(built), 17)
expect_true(all(is.finite(built$x)))
expect_true(all(is.finite(built$y)))
