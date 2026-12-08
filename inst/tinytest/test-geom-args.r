#!/usr/bin/Rscript
library(tinytest)
library(lwplot)

# geom_jitter / geom_text argument conflicts ------------------------------

expect_error(geom_jitter(width = 0.2, position = "identity"), "Specify either")
expect_error(geom_text(nudge_x = 1, position = "identity"), "Specify either")

j <- geom_jitter(width = 0.2, height = 0.1)
expect_true(inherits(j, "Layer"))
expect_true(inherits(j$position, "PositionJitter"))

t <- geom_text(nudge_x = 0.5, nudge_y = 0.25)
expect_true(inherits(t, "Layer"))
expect_true(inherits(t$position, "PositionNudge"))

# geom_abline defaults -----------------------------------------------------

expect_true(inherits(geom_abline(), "Layer"))
expect_true(inherits(geom_abline(slope = 2), "Layer"))
expect_true(inherits(geom_abline(intercept = 1), "Layer"))
