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

# coord_polar / coord_munch -----------------------------------------------

render(ggplot(iris, aes(Sepal.Length, Sepal.Width)) + geom_point() + coord_polar(theta = "y"))

p_inf <- ggplot(data.frame(x = c(1, 10, Inf), y = c(1, 2, 2)), aes(x, y)) +
  geom_path() + coord_polar()
render(p_inf)

md <- lwplot:::munch_data(data.frame(x = c(0, 1, 2, 0), y = c(0, 1, 0, 0), group = c(1, 1, 1, 2)))
expect_true(nrow(md) >= 4)
