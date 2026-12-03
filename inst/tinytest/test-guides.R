#!/usr/bin/Rscript
library(tinytest)
library(lwplot)

# test_that("colourbar trains without labels", {
  g <- guide_colorbar()
  sc <- scale_colour_continuous(limits = c(0, 4), labels = NULL)

  out <- lwplot:::guide_train(g, sc)
  expect_equal(names(out$key), c("colour", ".value"))
# })
