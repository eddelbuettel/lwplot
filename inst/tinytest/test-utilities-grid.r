#!/usr/bin/Rscript
library(tinytest)
library(lwplot)
library(grid)

# utilities-grid: width_cm / height_cm --------------------------------------

expect_equal(lwplot:::width_cm(rectGrob(width = unit(2, "cm"))), 2)
expect_equal(lwplot:::width_cm(unit(3, "cm")), 3)
expect_equal(lwplot:::width_cm(list(rectGrob(width = unit(1, "cm")))), 1)
expect_error(lwplot:::width_cm("a"), "Unknown input")
expect_error(lwplot:::height_cm("a"), "Unknown input")
