#!/usr/bin/Rscript
library(tinytest)
library(lwplot)

# scale_type ---------------------------------------------------------------

expect_message(lwplot:::scale_type(function(x) x), "Defaulting to continuous")
expect_equal(lwplot:::scale_type(function(x) x), "continuous")
expect_equal(lwplot:::scale_type(structure(1, class = "AsIs")), "identity")
expect_equal(lwplot:::scale_type(logical(3)), "discrete")
expect_equal(lwplot:::scale_type(factor("a")), "discrete")
expect_equal(lwplot:::scale_type(Sys.Date()), c("date", "continuous"))
expect_equal(lwplot:::scale_type(Sys.time()), c("datetime", "continuous"))
expect_equal(lwplot:::scale_type(ordered("a")), c("ordinal", "discrete"))
