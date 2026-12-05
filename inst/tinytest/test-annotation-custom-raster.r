library(tinytest)
library(lwplot)

base <- ggplot(data.frame(x = 1:2, y = 1:2), aes(x, y)) + geom_blank()
custom <- annotation_custom(grid::rectGrob(), xmin = 1, xmax = 2, ymin = 3, ymax = 4)
expect_true(inherits(custom, "LayerInstance"))
expect_identical(custom$geom, GeomCustomAnn)
expect_identical(custom$geom_params$xmin, 1)
expect_identical(custom$geom_params$xmax, 2)
expect_identical(custom$geom_params$ymin, 3)
expect_identical(custom$geom_params$ymax, 4)
expect_inherits(custom$geom_params$grob, "rect")
custom_grob <- layer_grob(base + custom, 2)[[1]]
expect_inherits(custom_grob, "rect")
expect_true(inherits(custom_grob$vp, "viewport"))
expect_error(layer_grob(base + custom + coord_polar(), 2),
  "only works with Cartesian")
first_id <- lwplot:::annotation_id()
second_id <- lwplot:::annotation_id()
expect_equal(second_id, first_id + 1)

raster <- matrix(c("red", "blue"), nrow = 1)
raster_layer <- annotation_raster(raster, 0, 1, 0, 1, interpolate = TRUE)
expect_true(inherits(raster_layer, "LayerInstance"))
expect_identical(raster_layer$geom, GeomRasterAnn)
expect_true(grDevices::is.raster(raster_layer$geom_params$raster))
expect_identical(raster_layer$geom_params$interpolate, TRUE)
raster_grob <- layer_grob(base + raster_layer, 2)[[1]]
expect_inherits(raster_grob, "rastergrob")
expect_true(raster_grob$interpolate)
expect_error(layer_grob(base + raster_layer + coord_polar(), 2),
  "only works with Cartesian")
