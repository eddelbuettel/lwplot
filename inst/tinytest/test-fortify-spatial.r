library(tinytest)
library(lwplot)

if (!requireNamespace("sp", quietly = TRUE)) exit_file("No 'sp' package")
if (!requireNamespace("maptools", quietly = TRUE)) exit_file("No 'maptools' package")

make_polygon <- function(x, y) {
  sp::Polygon(matrix(c(x, x + 1, x + 1, x, x, y, y, y + 1, y + 1, y), ncol = 2))
}
polygons_a <- sp::Polygons(list(make_polygon(0, 0)), ID = "a")
polygons_b <- sp::Polygons(list(make_polygon(2, 0)), ID = "b")
spatial_polygons <- sp::SpatialPolygons(list(polygons_a, polygons_b))
polygons_data <- sp::SpatialPolygonsDataFrame(spatial_polygons,
  data.frame(region = c("one", "two"), row.names = c("a", "b")))

spatial_data <- fortify(spatial_polygons)
expect_true(all(c("long", "lat", "order", "hole", "id", "piece", "group") %in% names(spatial_data)))
expect_equal(nrow(spatial_data), 10)
expect_true(all(is.finite(spatial_data$long)))
expect_true(all(is.finite(spatial_data$lat)))

unioned <- fortify(polygons_data, region = "region")
expect_true(all(c("long", "lat", "order", "id") %in% names(unioned)))
expect_equal(sort(unique(unioned$id)), c("one", "two"))
expect_identical(unioned$order, seq_len(nrow(unioned)))
expect_true(all(is.finite(unioned$long)))
expect_true(all(is.finite(unioned$lat)))

line_a <- sp::Line(matrix(c(0, 1, 0, 1), ncol = 2))
line_b <- sp::Line(matrix(c(2, 3, 0, 1), ncol = 2))
lines <- sp::Lines(list(line_a, line_b), ID = "line")
line_data <- fortify(line_a)
expect_identical(names(line_data), c("long", "lat", "order"))
expect_equal(line_data$long, c(0, 1))
expect_equal(line_data$lat, c(0, 1))
expect_identical(line_data$order, 1:2)

lines_data <- fortify(lines)
expect_identical(names(lines_data), c("long", "lat", "order", "piece", "id", "group"))
expect_equal(lines_data$long, c(0, 1, 2, 3))
expect_identical(lines_data$piece, factor(c(1, 1, 2, 2)))
expect_identical(lines_data$id, rep("line", 4))
expect_identical(lines_data$order, 1:4)
expect_true(all(is.factor(lines_data$group)))

spatial_lines <- sp::SpatialLines(list(lines))
spatial_lines_data <- sp::SpatialLinesDataFrame(spatial_lines,
  data.frame(value = 1, row.names = "line"))
fortified_lines <- fortify(spatial_lines_data)
expect_equal(fortified_lines, lines_data)
