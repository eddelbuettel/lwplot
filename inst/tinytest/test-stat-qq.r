#!/usr/bin/Rscript
library(tinytest)
library(lwplot)

# stat_qq ---------------------------------------------------------------

d <- data.frame(y = c(-2.1, -1.3, -0.5, 0, 0.4, 1.1, 1.8, 2.6))
b <- ggplot_build(ggplot(d, aes(sample = y)) + stat_qq())
out <- b$data[[1]]
expect_equal(nrow(out), 8)
expect_equal(out$theoretical, stats::qnorm(stats::ppoints(8)))
expect_equal(out$x, out$theoretical)
expect_equal(out$y, out$sample)

b2 <- ggplot_build(ggplot(d, aes(sample = y)) +
  stat_qq(distribution = stats::qunif, dparams = list(max = 1)))
expect_equal(b2$data[[1]]$theoretical, stats::qunif(stats::ppoints(8), max = 1))

b3 <- ggplot_build(ggplot(d, aes(sample = y)) + stat_qq(quantiles = c(0.1, 0.2, 0.3, 0.4, 0.5, 0.6, 0.7, 0.9)))
expect_equal(b3$data[[1]]$theoretical, stats::qnorm(c(0.1, 0.2, 0.3, 0.4, 0.5, 0.6, 0.7, 0.9)))

expect_identical(lwplot::geom_qq, lwplot::stat_qq)
