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

# legend placement ----------------------------------------------------------------

p_leg <- ggplot(mtcars, aes(wt, mpg, colour = factor(cyl))) + geom_point()
for (pos in c("left", "right", "bottom", "top")) {
  render(p_leg + theme(legend.position = pos))
}
render(p_leg + theme(legend.position = c(0.2, 0.8)))

# empty layers -> geom_blank -------------------------------------------------------

b_blank <- ggplot_build(ggplot(mtcars, aes(mpg, wt)))
expect_equal(nrow(b_blank$data[[1]]), nrow(mtcars))

# print.ggplot with viewport --------------------------------------------------------

p_vp <- ggplot(mtcars, aes(mpg, wt)) + geom_point()
local({
  grDevices::pdf(nullfile())
  on.exit(grDevices::dev.off())
  pushViewport(viewport(name = "outer"))
  print(p_vp, vp = "outer")
  print(p_vp, vp = viewport())
})
