#!/usr/bin/Rscript
library(tinytest)
library(lwplot)

# geom_bar binwidth deprecation ------------------------------------------

expect_warning(bar_layer <- geom_bar(binwidth = 0.5), "no longer has")
expect_true(inherits(bar_layer, "Layer"))
expect_equal(lwplot:::snake_class(bar_layer$stat), "stat_bin")
