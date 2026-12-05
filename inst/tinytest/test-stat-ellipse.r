library(tinytest)
library(lwplot)

d <- data.frame(
  x = c(-1, 1, -1, 1, 0),
  y = c(-1, -1, 1, 1, 0)
)
normal <- lwplot:::calculate_ellipse(d, c("x", "y"), type = "norm",
  level = 0.95, segments = 8)
expect_identical(dim(normal), c(9L, 2L))
expect_identical(names(normal), c("x", "y"))
expect_true(all(is.finite(as.matrix(normal))))
expect_equal(as.numeric(normal[1, ]), as.numeric(normal[9, ]))
expect_equal(colMeans(normal[-9, ]), colMeans(d))

angles <- (0:8) * 2 * pi / 8
euclid <- lwplot:::calculate_ellipse(d, c("x", "y"), type = "euclid",
  level = 2, segments = 8)
expected <- data.frame(x = 2 * cos(angles), y = 2 * sin(angles))
expect_equal(euclid, expected, tolerance = 1e-8)

expect_message(bad <- lwplot:::calculate_ellipse(d, c("x", "y"), type = "unknown",
  level = 0.95, segments = 8), "Unrecognized ellipse type")
expect_identical(dim(bad), c(1L, 2L))
expect_true(all(is.na(as.matrix(bad))))
expect_message(small <- lwplot:::calculate_ellipse(d[1:3, ], c("x", "y"), type = "norm",
  level = 0.95, segments = 8), "Too few points")
expect_identical(dim(small), c(1L, 2L))
expect_true(all(is.na(as.matrix(small))))

computed <- StatEllipse$compute_group(d, scales = NULL, type = "norm",
  level = 0.95, segments = 8)
expect_equal(computed, normal)
layer <- stat_ellipse(data = d, mapping = aes(x, y), type = "norm", segments = 8)
expect_true(inherits(layer, "ggproto"))
expect_identical(layer$stat, StatEllipse)
expect_identical(layer$stat_params$type, "norm")
expect_identical(layer$stat_params$segments, 8)
