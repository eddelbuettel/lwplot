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

plot_sf <- ggplot(polygons_data)
expect_true(inherits(plot_sf, "gg"))
expect_true(is.data.frame(plot_sf$data))
expect_true(all(c("long", "lat", "order", "id", "piece", "group", "hole") %in% names(plot_sf$data)))
built_sf <- ggplot_build(plot_sf + geom_polygon(aes(x = long, y = lat, group = group)))
expect_true(all(is.finite(built_sf$data[[1]]$x)))
expect_true(all(is.finite(built_sf$data[[1]]$y)))

expect_error(fortify(polygons_data, region = "nope"), "not found")

na_data <- sf::st_sf(data.frame(region = c(NA_character_, NA_character_)),
  geometry = sf::st_sfc(square_a, square_b, crs = 4326))
na_out <- fortify(na_data, region = "region")
expect_equal(nrow(na_out), 0)
expect_identical(names(na_out), c("long", "lat", "order", "id", "piece", "group", "hole"))

empty_out <- fortify(sf::st_sfc(list(), crs = 4326))
expect_equal(nrow(empty_out), 0)
expect_identical(names(empty_out), c("long", "lat", "order", "id", "piece", "group", "hole"))

empty_gc <- sf::st_geometrycollection(list())
gc_out <- fortify(sf::st_sfc(empty_gc, crs = 4326))
expect_equal(nrow(gc_out), 0)

multipoint <- sf::st_multipoint(matrix(c(0, 0, 1, 1, 2, 4), ncol = 2, byrow = TRUE))
mp_data <- fortify(sf::st_sfc(multipoint, crs = 4326))
expect_equal(mp_data$long, c(0, 1, 2))
expect_equal(mp_data$lat, c(0, 1, 4))
expect_identical(mp_data$piece, 1:3)
expect_identical(mp_data$id, rep(1L, 3))
expect_false(any(mp_data$hole))

multipolygon <- sf::st_multipolygon(list(square_a, square_b))
mpoly_data <- fortify(sf::st_sfc(multipolygon, crs = 4326))
expect_equal(nrow(mpoly_data), 10)
expect_identical(mpoly_data$piece, rep(c(1L, 2L), each = 5))
expect_identical(mpoly_data$id, rep(1L, 10))
expect_false(any(mpoly_data$hole))

hole_outer <- matrix(c(2, 6, 6, 2, 2, 2, 6, 6, 2, 2), ncol = 2)
hole_inner <- matrix(c(3, 5, 5, 3, 3, 3, 5, 5, 3, 3), ncol = 2)
mphole <- sf::st_multipolygon(list(square_a,
  sf::st_polygon(list(hole_outer, hole_inner))))
mphole_data <- fortify(sf::st_sfc(mphole, crs = 4326))
expect_equal(nrow(mphole_data), 15)
expect_identical(mphole_data$piece, rep(c(1L, 2L, 3L), each = 5))
expect_identical(mphole_data$hole, c(rep(FALSE, 10), rep(TRUE, 5)))

collection <- sf::st_geometrycollection(list(sf::st_point(c(5, 6)),
  sf::st_linestring(matrix(c(0, 1, 0, 1), ncol = 2))))
coll_data <- fortify(sf::st_sfc(collection, crs = 4326))
expect_equal(coll_data$long, c(5, 0, 1))
expect_equal(coll_data$lat, c(6, 0, 1))
expect_identical(coll_data$piece, c(1L, 2L, 2L))
expect_identical(coll_data$id, rep(1L, 3))

triangle <- sf::st_as_sfc("TRIANGLE ((0 0, 1 0, 1 1, 0 0))")
expect_error(fortify(triangle), "Unsupported geometry type")
circular <- sf::st_as_sfc("CIRCULARSTRING (0 0, 1 1, 2 0)")
expect_error(fortify(circular), "Unsupported geometry type")