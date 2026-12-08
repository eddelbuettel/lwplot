#!/usr/bin/Rscript
library(tinytest)
library(lwplot)

# stat-bin2d: adjust_breaks right = FALSE, discrete breaks --------------------

ab <- lwplot:::adjust_breaks(c(1, 2, 3), right = FALSE)
expect_equal(ab, c(1, 2, 3), tolerance = 1e-6)

ldd <- ggplot_build(ggplot(data.frame(f = factor(c("a", "b", "c")), y = 1:3),
  aes(f, y)) + stat_bin2d(geom = "tile"))
expect_equal(lwplot:::bin2d_breaks(ldd$panel$x_scales[[1]]), c(0.5, 1.5, 2.5, 3.5))
