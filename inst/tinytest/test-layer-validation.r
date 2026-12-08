#!/usr/bin/Rscript
library(tinytest)
library(lwplot)

# layer() validation ------------------------------------------------------

expect_error(lwplot:::layer(), "no geom")
expect_error(lwplot:::layer(geom = "point"), "no stat")
expect_error(lwplot:::layer(geom = "point", stat = StatIdentity), "no position")

expect_warning(
  lwplot:::layer(geom = "point", stat = StatIdentity, position = PositionIdentity,
    params = list(show_guide = TRUE)),
  "deprecated")

expect_warning(
  lwplot:::layer(geom = "point", stat = StatIdentity, position = PositionIdentity,
    show.legend = c(TRUE, FALSE)),
  "logical vector of length 1")

expect_error(lwplot:::find_subclass("Geom", "nonexistent"), "No geom called GeomNonexistent")
expect_error(ggplot(iris, list(1)), "Mapping should be created")

# annotate unequal lengths --------------------------------------------------

expect_error(annotate("text", x = 1:2, y = 1:3, label = "a"),
  "Unequal parameter lengths: x \\(2\\), y \\(3\\)")
