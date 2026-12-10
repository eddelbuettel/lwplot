library(tinytest)
library(lwplot)

if (!requireNamespace("sf", quietly = TRUE)) exit_file("No 'sf' package")

make_square <- function(x = 0, y = 0, height = 1, width = 1) {
  delx <- width / 2
  dely <- height / 2
  sf::st_polygon(list(matrix(c(x + delx, x - delx, x - delx, x + delx, x + delx,
    y - dely, y - dely, y + dely, y + dely, y - dely), ncol = 2)))
}

make_hole <- function(x = 0, y = 0, height = .5, width = .5) {
  delx <- width / 2
  dely <- height / 2
  outer <- matrix(c(x + delx, x - delx, x - delx, x + delx, x + delx,
    y - dely, y - dely, y + dely, y + dely, y - dely), ncol = 2)
  inner <- matrix(c(x + delx / 2, x - delx / 2, x - delx / 2, x + delx / 2, x + delx / 2,
    y - dely / 2, y - dely / 2, y + dely / 2, y + dely / 2, y - dely / 2), ncol = 2)
  sf::st_polygon(list(outer, inner))
}

geoms <- sf::st_sfc(make_square(), make_hole(), make_square(1, 0), make_square(2, 0),
  make_square(0, 1), make_square(0, 3), crs = 4326)
fake_sf <- sf::st_sf(data.frame(ids = 1:6), geometry = geoms)

fake_df <- fortify(fake_sf)
expect_true(all(c("long", "lat", "order", "hole", "id", "piece", "group") %in% names(fake_df)))
expect_equal(nrow(fake_df), 35)
expect_equal(sum(fake_df$hole), 5)
expect_identical(fake_df$order, seq_len(nrow(fake_df)))
expect_true(all(is.finite(fake_df$long)))
expect_true(all(is.finite(fake_df$lat)))

expect_equivalent(fortify(geoms), fake_df)

rev_sf <- fake_sf[6:1, ]
rev_df <- fortify(rev_sf)
for (i in seq_len(nrow(fake_sf))) {
  expect_equivalent(rev_df[rev_df$id == i, c("long", "lat", "piece", "hole")],
    fake_df[fake_df$id == nrow(fake_sf) + 1 - i, c("long", "lat", "piece", "hole")])
}

reg_sf <- sf::st_sf(data.frame(region = c("a", "a", "b")),
  geometry = sf::st_sfc(make_square(0, 0), make_square(1, 0), make_square(5, 5), crs = 4326))
reg_df <- fortify(reg_sf, region = "region")
expect_equal(sort(unique(reg_df$id)), c("a", "b"))
expect_identical(reg_df$order, seq_len(nrow(reg_df)))
expect_true(all(is.finite(reg_df$long)))
expect_true(all(is.finite(reg_df$lat)))