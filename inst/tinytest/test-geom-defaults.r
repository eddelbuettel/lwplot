library(tinytest)
library(lwplot)

local({
  old <- GeomPoint$default_aes
  on.exit(GeomPoint$default_aes <- old, add = TRUE)
  update_geom_defaults("point", list(colour = "darkblue"))
  expect_identical(GeomPoint$default_aes$colour, "darkblue")
  plot <- ggplot(data.frame(x = 1:2, y = 1:2), aes(x, y)) + geom_point()
  expect_identical(layer_data(plot)$colour, rep("darkblue", 2))
})

point <- ggproto("TestGeomPoint", GeomPoint)
update_geom_defaults(point, list(colour = "red", size = 4))
expect_identical(point$default_aes$colour, "red")
expect_identical(point$default_aes$size, 4)
expect_error(update_geom_defaults(1, list(colour = "red")), "`geom` must be")

local({
  old <- StatBin$default_aes
  on.exit(StatBin$default_aes <- old, add = TRUE)
  update_stat_defaults("bin", list(y = quote(..density..)))
  expect_identical(StatBin$default_aes$y, quote(..density..))
})

bin <- ggproto("TestStatBin", StatBin)
update_stat_defaults(bin, list(y = quote(..ncount..)))
expect_identical(bin$default_aes$y, quote(..ncount..))
expect_error(update_stat_defaults(1, list(y = quote(..count..))), "`stat` must be")
