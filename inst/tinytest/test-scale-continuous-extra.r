#!/usr/bin/Rscript
library(tinytest)
library(lwplot)

# scale_x_reverse / scale_x_sqrt / scale_y_sqrt -----------------------------

sr <- scale_x_reverse()
expect_equal(sr$transform(c(1, 10)), c(-1, -10))
sq <- scale_x_sqrt()
expect_equal(sq$transform(c(1, 4, 9)), c(1, 2, 3))
sqy <- scale_y_sqrt()
expect_equal(sqy$transform(c(1, 4, 9)), c(1, 2, 3))
