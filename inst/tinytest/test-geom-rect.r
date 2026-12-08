#!/usr/bin/Rscript
library(tinytest)
library(lwplot)
library(grid)

render <- function(p) {
  g <- ggplot_gtable(ggplot_build(p))
  grDevices::pdf(nullfile())
  on.exit(grDevices::dev.off())
  grid.draw(g)
  invisible(g)
}

# rect_to_poly (geom-rect) ---------------------------------------------------

rp <- lwplot:::rect_to_poly(0, 1, 0, 2)
expect_equal(rp$x, c(0, 1, 1, 0, 0))
expect_equal(rp$y, c(2, 2, 0, 0, 2))

# geom_rect draw_group ----------------------------------------------------------

render(ggplot(data.frame(xmin = 0, xmax = 1, ymin = 0, ymax = 1),
  aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax)) + geom_rect())
