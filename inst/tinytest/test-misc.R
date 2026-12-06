#!/usr/bin/Rscript
library(tinytest)
library(lwplot)

## check the fallback fortify.default() not covered by other tests
expect_error(fortify(NA))

## not called otherwise
expect_inherits(scale_alpha_discrete(c(1L,3L,5L)), "ScaleDiscrete")
expect_error(scale_shape_continuous(1))
