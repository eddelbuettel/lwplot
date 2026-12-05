#!/usr/bin/Rscript
library(tinytest)
library(lwplot)

res1 <- benchplot(ggplot(mtcars, aes(mpg, wt)) + geom_point())
expect_inherits(res1, "data.frame")
expect_equal(nrow(res1), 5)
expect_equal(ncol(res1), 4)
expect_true(as.numeric(res1[5, 4]) >= 0)

res2 <- benchplot(ggplot(mtcars, aes(mpg, wt)) + geom_point() + facet_grid(. ~ cyl))
expect_inherits(res2, "data.frame")
expect_equal(nrow(res2), 5)
expect_equal(ncol(res2), 4)
expect_true(as.numeric(res2[5, 4]) >= 0)

# this might fail under weird load
#expect_true(as.numeric(res1[5,4]) < as.numeric(res2[5,4]))
