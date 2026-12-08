#!/usr/bin/Rscript
library(tinytest)
library(lwplot)

# manual scales for size/shape/linetype/alpha -------------------------------

sm <- scale_size_manual(values = c(a = 1, b = 3))
expect_equal(sm$map(c("a", "b")), c(1, 3))
sh <- scale_shape_manual(values = c(a = 4, b = 5))
expect_equal(sh$map(c("a", "b")), c(4, 5))
sl <- scale_linetype_manual(values = c(a = "solid", b = "dashed"))
expect_equal(sl$map(c("a", "b")), c("solid", "dashed"))
sa <- scale_alpha_manual(values = c(a = 0.5, b = 1))
expect_equal(sa$map(c("a", "b")), c(0.5, 1))
