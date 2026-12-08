#!/usr/bin/Rscript
library(tinytest)
library(lwplot)
library(grid)

# grobX / grobY for absoluteGrob --------------------------------------------------

ag <- lwplot:::absoluteGrob(gList(rectGrob()), xmin = 0.25, ymin = 0.75)
expect_equal(grobX(ag, "west"), 0.25)
expect_equal(grobY(ag, "south"), 0.75)
expect_equal(as.numeric(grobWidth(ag)), as.numeric(grobWidth(rectGrob())))
expect_equal(as.numeric(grobHeight(ag)), as.numeric(grobHeight(rectGrob())))

# fallback into children (grob-absolute) -----------------------------------------

ag2 <- lwplot:::absoluteGrob(gList(rectGrob(width = unit(2, "cm"), height = unit(1, "cm"))),
  xmin = 0.25, ymin = 0.75)
expect_equal(as.numeric(grobX(ag2, "east")), as.numeric(grobX(gList(rectGrob(width = unit(2, "cm"), height = unit(1, "cm"))), "east")))
expect_equal(as.numeric(grobY(ag2, "north")), as.numeric(grobY(gList(rectGrob(width = unit(2, "cm"), height = unit(1, "cm"))), "north")))
