library(tinytest)
library(lwplot)

if (!requireNamespace("maps", quietly = TRUE)) exit_file("No 'maps' package")
if (!requireNamespace("mapproj", quietly = TRUE)) exit_file("No 'mapproj' package")

iowa <- maps::map("state", regions = "iowa", plot = FALSE, fill = TRUE)
iowa_data <- fortify(iowa)
expect_identical(names(iowa_data), c("long", "lat", "group", "order", "region", "subregion"))
expect_true(all(stats::complete.cases(iowa_data[c("long", "lat")])))
expect_identical(iowa_data$order, seq_len(nrow(iowa_data)))
expect_true(all(iowa_data$group >= 1))
expect_true(all(iowa_data$region == "iowa"))
expect_true("subregion" %in% names(iowa_data))

map_data_iowa <- map_data("state", "iowa")
expect_equal(map_data_iowa, iowa_data)
border <- borders("state", "iowa", fill = NA, colour = "black")
expect_true(inherits(border, "LayerInstance"))
expect_identical(border$geom, GeomPolygon)
expect_equal(border$data, iowa_data)
expect_false(border$inherit.aes)
expect_identical(border$aes_params$colour, "black")

positions <- data.frame(
  region = rep(c("one", "two"), each = 4),
  long = c(0, 1, 1, 0, 2, 3, 3, 2),
  lat = c(0, 0, 1, 1, 0, 0, 1, 1),
  group = rep(1:2, each = 4)
)
values <- data.frame(id = c("one", "two"), value = c(1, 2))
map_plot <- ggplot(values, aes(map_id = id, fill = value)) +
  geom_map(map = positions) +
  expand_limits(x = positions$long, y = positions$lat)
map_layer <- map_plot$layers[[1]]
expect_identical(map_layer$geom, GeomMap)
expect_identical(map_layer$geom_params$map$id, positions$region)
expect_identical(map_layer$geom_params$map$x, positions$long)
expect_identical(map_layer$geom_params$map$y, positions$lat)
map_grob <- layer_grob(map_plot)[[1]]
expect_inherits(map_grob, "polygon")
expect_equal(length(map_grob$x), 8)
expect_identical(map_grob$gp$fill, alpha(c("#132B43", "#56B1F7"), NA))

annotation_plot <- ggplot(data.frame(x = c(0, 3), y = c(0, 1)), aes(x, y)) +
  geom_blank() + annotation_map(positions, fill = "grey50", colour = "black")
annotation_grob <- layer_grob(annotation_plot, 2)[[1]]
expect_inherits(annotation_grob, "polygon")
expect_equal(length(annotation_grob$x), 8)
expect_identical(annotation_grob$gp$col, rep("black", 2))

coord <- coord_map("mercator", orientation = c(90, 0, 0),
  xlim = c(-10, 10), ylim = c(-5, 5))
expect_true(inherits(coord, "CoordMap"))
expect_identical(coord$projection, "mercator")
expect_identical(coord$orientation, c(90, 0, 0))
expect_identical(coord$limits, list(x = c(-10, 10), y = c(-5, 5)))
expect_identical(coord$params, list())
projected <- lwplot:::mproject(coord, c(-10, 0, 10), c(-5, 0, 5), coord$orientation)
expect_true(all(c("x", "y", "range") %in% names(projected)))
expect_equal(length(projected$x), 3)
expect_equal(length(projected$y), 3)
expect_true(all(is.finite(projected$x)))
expect_true(all(is.finite(projected$y)))
expect_equal(length(projected$range), 4)
