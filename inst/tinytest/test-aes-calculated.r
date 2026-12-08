#!/usr/bin/Rscript
library(tinytest)
library(lwplot)

# aes-calculated: find_vars / strip_dots ------------------------------------

fv <- lwplot:::find_vars(pairlist(x = quote(mpg), y = quote(wt)))
expect_equal(unname(fv), c("mpg", "wt"))
expect_error(lwplot:::find_vars(mean), "Unknown input")
expect_error(lwplot:::strip_dots(mean), "Unknown input")
expect_equal(lwplot:::strip_dots(quote(..count..)), quote(count))
expect_true(lwplot:::is_calculated_aes(list(y = quote(..density..))))
expect_false(lwplot:::is_calculated_aes(list(y = quote(mpg))))
