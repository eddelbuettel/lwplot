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

# annotation_logticks ----------------------------------------------------------

dl <- data.frame(x = c(1, 2, 3, 10, 20, 100), y = 1:6)
render(ggplot(dl, aes(x, y)) + geom_point() + scale_x_log10() +
  annotation_logticks(sides = "trbl"))
render(ggplot(dl, aes(x, y)) + geom_point() + scale_x_log10() +
  annotation_logticks(color = "red"))
render(ggplot(dl, aes(x, y)) + geom_point() + scale_x_log10() +
  annotation_logticks(scaled = FALSE))
render(ggplot(dl, aes(x, y)) + geom_point() + scale_x_log10() +
  annotation_logticks(base = 2))

lt <- lwplot:::calc_logticks()
expect_equal(nrow(lt), 10)
expect_equal(lt$value, c(1:9, 10))
expect_equal(lt$end[1], 0.3)
expect_equal(lt$end[5], 0.2)
expect_equal(lt$end[-c(1, 5, 10)], rep(0.1, 7))
expect_equal(lt$end[10], 0.3)

lt2 <- lwplot:::calc_logticks(base = 2, ticks_per_base = 3)
expect_true(nrow(lt2) > 0)
