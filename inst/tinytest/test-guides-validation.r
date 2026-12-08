#!/usr/bin/Rscript
library(tinytest)
library(lwplot)

# build_guides returns zeroGrob when no guides (guides-) ----------------------

p3 <- ggplot(mtcars, aes(wt, mpg)) + geom_point()
ld3 <- ggplot_build(p3)
gz <- lwplot:::build_guides(ld3$plot$scales, ld3$plot$layers, ld3$plot$mapping,
  "bottom", lwplot:::plot_theme(ld3$plot), ld3$plot$guides, ld3$plot$labels)
expect_true(inherits(gz, "zeroGrob"))

# guide validation errors (guides-) ---------------------------------------------

expect_error(
  ggplot_gtable(ggplot_build(ggplot(mtcars, aes(wt, mpg, colour = factor(cyl))) +
    geom_point() + guides(colour = 42))),
  "Unknown guide: 42")

expect_error(
  ggplot_gtable(ggplot_build(ggplot(mtcars, aes(wt, mpg, alpha = mpg)) +
    geom_point() + scale_alpha_continuous(guide = guide_colourbar()))),
  "cannot be used for")

expect_error(
  ggplot_gtable(ggplot_build(ggplot(mtcars, aes(wt, mpg, colour = mpg)) +
    geom_point() + scale_colour_gradient(guide = guide_legend(title.position = "foo")))),
  "title position")

# guide order (sprintf branch, guides-) -----------------------------------------

expect_true(inherits(ggplot_gtable(ggplot_build(
  ggplot(mtcars, aes(wt, mpg, colour = mpg)) + geom_point() +
  scale_colour_gradient(guide = guide_colourbar(order = 2)))), "gtable"))
