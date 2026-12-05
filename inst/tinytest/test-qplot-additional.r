library(tinytest)
library(lwplot)

df <- data.frame(x = 1:4, y = c(2, 4, 3, 5),
  g = factor(c("a", "a", "b", "b")), h = factor(c("c", "d", "c", "d")))
expect_warning(qplot(x, data = df, stat = "bin"), "`stat` is deprecated")
expect_warning(qplot(x, data = df, position = "identity"), "`position` is deprecated")
expect_error(qplot(x, data = df, geom = 1), "`geom` must be a character vector")

qq <- qplot(sample = x, data = df)
expect_identical(qq$layers[[1]]$stat, StatQq)
bar <- qplot(g, data = df)
expect_identical(bar$layers[[1]]$stat, StatCount)
expect_identical(bar$layers[[1]]$geom, GeomBar)
only_y <- qplot(y = y, data = df)
expect_identical(only_y$layers[[1]]$geom, GeomPoint)
expect_equal(layer_data(only_y)$x, seq_len(nrow(df)))

wrapped <- qplot(x, y, data = df, facets = ~g)
expect_true(inherits(wrapped$facet, "wrap"))
gridded <- qplot(x, y, data = df, facets = g ~ h)
expect_true(inherits(gridded$facet, "grid"))
local({
  x <- 1:4
  y <- 4:1
  g <- factor(c("a", "a", "b", "b"))
  plot <- qplot(x, y, facets = ~g)
  expect_identical(plot$data$g, g)
})

titled <- qplot(x, y, data = df, main = "Fixed title", xlab = "X", ylab = "Y", asp = 2)
expect_identical(titled$labels$title, "Fixed title")
expect_identical(titled$labels$x, "X")
expect_identical(titled$labels$y, "Y")
expect_identical(titled$theme$aspect.ratio, 2)
logged <- qplot(x, y, data = df, log = "xy")
expect_identical(logged$scales$scales[[1]]$trans$name, "log10")
expect_identical(logged$scales$scales[[2]]$trans$name, "log10")
limited <- qplot(x, y, data = df, xlim = c(1, 4), ylim = c(0, 6))
expect_identical(limited$scales$scales[[1]]$limits, c(1, 4))
expect_identical(limited$scales$scales[[2]]$limits, c(0, 6))
constant <- qplot(x, y, data = df, colour = I("red"))
expect_identical(constant$layers[[1]]$aes_params$colour, I("red"))
expect_false("colour" %in% names(constant$mapping))
