#!/usr/bin/Rscript
library(tinytest)
library(lwplot)

# test_that("width_cm and height_cm work with unit arithmetic", {
  x <- 2 * unit(1, "cm")

  expect_equal(lwplot:::width_cm(x), 2)
  expect_equal(lwplot:::height_cm(x), 2)
# })
