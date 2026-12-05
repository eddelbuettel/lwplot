library(tinytest)
library(lwplot)

point_aes <- lwplot:::aesthetics(GeomPoint)
expect_identical(attr(point_aes, "required"), c("x", "y"))
expect_true(all(c("x", "y", "shape", "colour", "size") %in% point_aes))

no_required <- ggproto("NoRequired", Geom,
  required_aes = character(),
  default_aes = aes(colour = "red", alpha = NA)
)
expect_identical(lwplot:::aesthetics(no_required), c("alpha", "colour"))

no_defaults <- ggproto("NoDefaults", Geom,
  required_aes = c("y", "x"),
  default_aes = aes()
)
expect_identical(lwplot:::aesthetics(no_defaults), c("x", "y"))

expect_identical(lwplot:::geom_aesthetics("point"), point_aes)
bin_aes <- lwplot:::stat_aesthetics("bin")
expect_identical(bin_aes, lwplot:::aesthetics(StatBin))

point_rd <- lwplot:::rd_aesthetics("geom", "point")
expect_true(grepl("\\code{geom_point}", point_rd, fixed = TRUE))
expect_true(grepl("\\strong{x}", point_rd, fixed = TRUE))
expect_true(grepl("\\strong{y}", point_rd, fixed = TRUE))
expect_true(grepl("\\code{shape}", point_rd, fixed = TRUE))
expect_true(grepl("\\itemize{", point_rd, fixed = TRUE))

bin_rd <- lwplot:::rd_aesthetics("stat", "bin")
expect_true(grepl("\\code{stat_bin}", bin_rd, fixed = TRUE))
expect_true(grepl("\\strong{x}", bin_rd, fixed = TRUE))
expect_true(grepl("\\itemize{", bin_rd, fixed = TRUE))
