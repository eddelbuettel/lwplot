#!/usr/bin/Rscript
library(tinytest)
library(lwplot)

empty_output <- capture.output(summary(ggplot()))
expect_true(any(grepl("faceting:", empty_output, fixed = TRUE)))
expect_true(any(grepl("facet_null", empty_output, fixed = TRUE)))
expect_false(any(grepl("mapping:", empty_output, fixed = TRUE)))
expect_false(any(grepl("geom_point", empty_output, fixed = TRUE)))

plot <- ggplot(mtcars[1:3, ], aes(mpg, wt, colour = factor(cyl))) +
  geom_point() +
  scale_colour_manual(values = c("red", "green", "blue"))
output <- capture.output(summary(plot))

expect_true(any(grepl("data:", output, fixed = TRUE)))
expect_true(any(grepl("3x11", output, fixed = TRUE)))
expect_true(any(grepl("mapping:", output, fixed = TRUE)))
expect_true(any(grepl("x = mpg", output, fixed = TRUE)))
expect_true(any(grepl("y = wt", output, fixed = TRUE)))
expect_true(any(grepl("colour = factor(cyl)", output, fixed = TRUE)))
expect_true(any(grepl("scales:", output, fixed = TRUE)))
expect_true(any(grepl("colour", output, fixed = TRUE)))
expect_true(any(grepl("faceting:", output, fixed = TRUE)))
expect_true(any(grepl("facet_null", output, fixed = TRUE)))
expect_true(any(grepl("-----------------------------------", output, fixed = TRUE)))
expect_true(any(grepl("geom_point", output, fixed = TRUE)))
expect_true(any(grepl("stat_identity", output, fixed = TRUE)))
expect_true(any(grepl("position_identity", output, fixed = TRUE)))
