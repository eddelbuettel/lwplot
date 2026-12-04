#!/usr/bin/Rscript
library(tinytest)
library(lwplot)

# test_that("colourbar trains without labels", {
  g <- guide_colorbar()
  sc <- scale_colour_continuous(limits = c(0, 4), labels = NULL)

  out <- lwplot:::guide_train(g, sc)
  expect_equal(names(out$key), c("colour", ".value"))
# })

guide_list <- guides(list(color = "legend", shape = "none"))
expect_true(inherits(guide_list, "guides"))
expect_identical(names(guide_list), c("colour", "shape"))

expect_warning(non_colour <- lwplot:::guide_train(guide_colorbar(), scale_size_continuous()),
  "colorbar guide needs colour or fill scales")
expect_null(non_colour)
expect_warning(discrete <- lwplot:::guide_train(guide_colorbar(), scale_colour_discrete()),
  "colorbar guide needs continuous scales")
expect_null(discrete)

render_guides <- function(plot) {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  grob <- ggplotGrob(plot)
  grid::grid.draw(grob)
  grob
}

df <- data.frame(x = 1:4, y = c(1, 3, 2, 4), group = letters[1:4])
colour_legend <- guide_legend(
  title = "Group", nrow = 2, byrow = TRUE, reverse = TRUE,
  keywidth = 1, keyheight = 1, override.aes = list(size = 3)
)
shape_legend <- guide_legend(
  title = "Group", nrow = 2, byrow = TRUE, reverse = TRUE,
  keywidth = 1, keyheight = 1
)
expect_true(grid::is.unit(colour_legend$keywidth))
expect_true(grid::is.unit(colour_legend$keyheight))

discrete_plot <- ggplot(df, aes(x, y, colour = group, shape = group)) +
  geom_point() +
  guides(colour = colour_legend, shape = shape_legend) +
  theme(legend.position = "bottom", legend.box = "horizontal")
discrete_grob <- render_guides(discrete_plot)
expect_true(inherits(discrete_grob, "gtable"))
expect_true(any(grepl("guide-box", discrete_grob$layout$name, fixed = TRUE)))

x_bar <- guide_colorbar(
  title = "X", direction = "horizontal", reverse = TRUE,
  barwidth = 5, barheight = 0.5, raster = FALSE
)
y_bar <- guide_colorbar(
  title = "Y", direction = "horizontal", nbin = 10, ticks = FALSE
)
expect_true(grid::is.unit(x_bar$barwidth))
expect_true(grid::is.unit(x_bar$barheight))
expect_true(x_bar$reverse)
expect_false(y_bar$ticks)

continuous_plot <- ggplot(df, aes(x, y, colour = x, fill = y)) +
  geom_point(shape = 21) +
  guides(colour = x_bar, fill = y_bar) +
  theme(legend.position = "bottom", legend.box = "horizontal")
continuous_grob <- render_guides(continuous_plot)
expect_true(inherits(continuous_grob, "gtable"))
expect_true(any(grepl("guide-box", continuous_grob$layout$name, fixed = TRUE)))
