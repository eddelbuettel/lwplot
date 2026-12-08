#!/usr/bin/Rscript
library(tinytest)
library(lwplot)

# scales_train_df / scales_map_df with empty data (scales-) -------------------

ld <- ggplot_build(ggplot(mtcars, aes(wt, mpg)) + geom_point())
expect_null(lwplot:::scales_train_df(ld$plot$scales, data.frame()))
expect_equal(nrow(lwplot:::scales_map_df(ld$plot$scales, data.frame())), 0)

# scales_add_missing adds x/y scales when missing (scales-) ---------------------

p_missing <- ggplot(mtcars) + geom_point(aes(wt, mpg))
expect_equal(length(p_missing$scales$scales), 0)
ld2 <- ggplot_build(p_missing)
expect_true(all(c("x", "y") %in% ld2$plot$scales$input()))

# scales_add_defaults with NULL aesthetics --------------------------------------

expect_null(lwplot:::scales_add_defaults(ld$plot$scales, mtcars, NULL, globalenv()))
