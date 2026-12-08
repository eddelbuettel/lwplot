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

# geom_step / stairstep --------------------------------------------------

p <- data.frame(x = 1:5, y = c(3, 1, 4, 1, 5))

hv <- lwplot:::stairstep(p, direction = "hv")
expect_equal(nrow(hv), 9)
expect_equal(hv$x, c(1, 2, 2, 3, 3, 4, 4, 5, 5))
expect_equal(hv$y, c(3, 3, 1, 1, 4, 4, 1, 1, 5))

vh <- lwplot:::stairstep(p, direction = "vh")
expect_equal(vh$x, c(1, 1, 2, 2, 3, 3, 4, 4, 5))
expect_equal(vh$y, c(3, 1, 1, 4, 4, 1, 1, 5, 5))

expect_error(lwplot:::stairstep(p, direction = "xy"), "should be")

render(ggplot(p, aes(x, y)) + geom_step())
render(ggplot(p, aes(x, y)) + geom_step(direction = "vh"))
