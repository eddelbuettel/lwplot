#!/usr/bin/Rscript
library(tinytest)
library(lwplot)

# coord_trans deprecated arguments ------------------------------------------

## requires ggplot2 installed
#expect_error(coord_trans(xtrans = "reverse"), "deprecated")
#expect_error(coord_trans(ytrans = "log2"), "deprecated")
expect_true(inherits(coord_trans(x = "log10"), "CoordTrans"))

# coord_trans with explicit limits (train_trans limits branch) ---------------

ld_lim <- ggplot_build(ggplot(data.frame(x = 1:10, y = 1:10), aes(x, y)) +
  geom_point() + coord_trans(x = "log10", limx = c(1, 100)))
expect_equal(length(ld_lim$data), 1)

# transform_value with NULL value -------------------------------------------

expect_null(lwplot:::transform_value(identity_trans(), NULL, c(0, 1)))
