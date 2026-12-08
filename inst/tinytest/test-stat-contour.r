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

# stat_contour ---------------------------------------------------------------

df3 <- expand.grid(x = 1:3, y = 1:3)
df3$z <- as.vector(matrix(c(1, 2, 3, 4, 5, 6, 7, 8, 9), 3, 3))

cl <- lwplot:::contour_lines(df3, breaks = c(2, 4, 6))
expect_true(nrow(cl) > 0)
expect_true(all(c("x", "y", "level", "piece") %in% names(cl)))

dfc <- df3
dfc$z <- 1
expect_warning(cl0 <- lwplot:::contour_lines(dfc, breaks = pretty(range(dfc$z), 10)),
  "Not possible to generate contour data")
expect_equal(nrow(cl0), 0)

render(ggplot(df3, aes(x = x, y = y, z = z)) + stat_contour())

# poly_dir orientation helper ------------------------------------------------

expect_equal(lwplot:::poly_dir(c(5, 6, 4, 1, 1), c(0, 4, 5, 5, 0)), -1)
expect_equal(lwplot:::poly_dir(c(1, 1, 4, 6, 5), c(0, 5, 5, 4, 0)), 1)
