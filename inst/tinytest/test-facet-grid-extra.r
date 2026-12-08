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

# facet_grid switch ----------------------------------------------------------------

expect_error(render(ggplot(mtcars, aes(wt, mpg)) + geom_point() +
  facet_grid(am ~ cyl, switch = "z")), "must be either")

render(ggplot(mtcars, aes(wt, mpg)) + geom_point() +
  facet_grid(am ~ cyl, switch = "y"))
render(ggplot(mtcars, aes(wt, mpg)) + geom_point() +
  facet_grid(am ~ cyl, switch = "x"))
render(ggplot(mtcars, aes(wt, mpg)) + geom_point() +
  facet_grid(am ~ cyl, switch = "both"))

expect_error(facet_grid(. ~ .), "Must specify at least one variable")

# empty top strip -> gtable_row_spacer path ---------------------------------------

render(ggplot(mtcars, aes(wt, mpg)) + geom_point() + facet_grid(. ~ cyl))

# facet-grid: coord_fixed aspect, free space, panel.ontop -------------------------

render(ggplot(mtcars, aes(wt, mpg)) + geom_point() +
  facet_grid(cyl ~ am) + coord_fixed())
render(ggplot(mtcars, aes(wt, mpg)) + geom_point() +
  facet_grid(cyl ~ am, space = "free_x"))
render(ggplot(mtcars, aes(wt, mpg)) + geom_point() +
  facet_grid(cyl ~ am, space = "free_y"))
render(ggplot(mtcars, aes(wt, mpg)) + geom_point() +
  facet_grid(cyl ~ am) + theme(panel.ontop = TRUE))
