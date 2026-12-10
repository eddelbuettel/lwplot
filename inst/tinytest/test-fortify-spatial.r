library(tinytest)
library(lwplot)

if (!requireNamespace("sf", quietly = TRUE)) exit_file("No 'sf' package")

make_square <- function(x, y) {
  sf::st_polygon(list(matrix(c(x, x + 1, x + 1, x, x, y, y, y + 1, y + 1, y), ncol = 2)))
}

square_a <- make_square(0, 0)
square_b <- make_square(2, 0)
spatial_data <- fortify(sf::st_sfc(square_a, square_b, crs = 4326))
expect_true(all(c("long", "lat", "order", "hole", "id", "piece", "group") %in% names(spatial_data)))
expect_equal(nrow(spatial_data), 10)
expect_true(all(is.finite(spatial_data$long)))
expect_true(all(is.finite(spatial_data$lat)))
expect_identical(spatial_data$order, seq_len(nrow(spatial_data)))
expect_identical(spatial_data$id, rep(1:2, each = 5))
expect_false(any(spatial_data$hole))

polygons_data <- sf::st_sf(data.frame(region = c("one", "two"), row.names = c("a", "b")),
  geometry = sf::st_sfc(square_a, square_b, crs = 4326))
unioned <- fortify(polygons_data, region = "region")
expect_true(all(c("long", "lat", "order", "id") %in% names(unioned)))
expect_equal(sort(unique(unioned$id)), c("one", "two"))
expect_identical(unioned$order, seq_len(nrow(unioned)))
expect_true(all(is.finite(unioned$long)))
expect_true(all(is.finite(unioned$lat)))

line_a <- sf::st_linestring(matrix(c(0, 1, 0, 1), ncol = 2))
line_data <- fortify(sf::st_sfc(line_a, crs = 4326))
expect_true(all(c("long", "lat", "order") %in% names(line_data)))
expect_equal(line_data$long, c(0, 1))
expect_equal(line_data$lat, c(0, 1))
expect_identical(line_data$order, 1:2)

lines <- sf::st_multilinestring(list(matrix(c(0, 1, 0, 1), ncol = 2), matrix(c(2, 3, 0, 1), ncol = 2)))
lines_data <- fortify(sf::st_sfc(lines, crs = 4326))
expect_true(all(c("long", "lat", "order", "piece", "id", "group") %in% names(lines_data)))
expect_equal(lines_data$long, c(0, 1, 2, 3))
expect_identical(lines_data$piece, c(1L, 1L, 2L, 2L))
expect_identical(lines_data$id, rep(1L, 4))
expect_identical(lines_data$order, 1:4)
expect_true(all(is.factor(lines_data$group)))

sf_lines <- sf::st_sf(data.frame(value = 1, row.names = "line"),
  geometry = sf::st_sfc(lines, crs = 4326))
fortified_lines <- fortify(sf_lines)
expect_equal(fortified_lines, lines_data)