library(tinytest)
library(lwplot)

colour_gradient2 <- scale_colour_gradient2(
  low = "black", mid = "white", high = "red", midpoint = 5
)
colour_gradient2$train_df(data.frame(colour = c(0, 10)))
expect_equal(colour_gradient2$map_df(data.frame(colour = c(0, 5, 10)))[[1]],
  c("#000000", "#FFFFFF", "#FF0000"))
fill_gradient2 <- scale_fill_gradient2(
  low = "black", mid = "white", high = "red", midpoint = 5
)
fill_gradient2$train_df(data.frame(fill = c(0, 10)))
expect_equal(fill_gradient2$map_df(data.frame(fill = c(0, 5, 10)))[[1]],
  c("#000000", "#FFFFFF", "#FF0000"))
expect_equal(lwplot:::mid_rescaler(5)(c(0, 5, 10), from = c(0, 10)),
  c(0, 0.5, 1))

colour_gradientn <- scale_colour_gradientn(colors = c("black", "white"))
colour_gradientn$train_df(data.frame(colour = c(0, 1)))
expect_equal(colour_gradientn$map_df(data.frame(colour = c(0, 1)))[[1]],
  c("#000000", "#FFFFFF"))
fill_gradientn <- scale_fill_gradientn(colours = c("black", "white"))
fill_gradientn$train_df(data.frame(fill = c(0, 1)))
expect_equal(fill_gradientn$map_df(data.frame(fill = c(0, 1)))[[1]],
  c("#000000", "#FFFFFF"))

radius <- scale_radius(range = c(1, 6))
radius$train_df(data.frame(size = c(0, 10)))
expect_equal(radius$map_df(data.frame(size = c(0, 5, 10)))[[1]], c(1, 3.5, 6))
expect_warning(discrete_size <- scale_size_discrete(), "not advised")
expect_equal(discrete_size$palette(3), sqrt(seq(2^2, 6^2, length.out = 3)))
size_area <- scale_size_area(max_size = 8)
size_area$train_df(data.frame(size = c(0, 4)))
expect_equal(size_area$map_df(data.frame(size = c(0, 4)))[[1]], c(0, 8))
expect_identical(scale_size_datetime()$trans$name, "time")
expect_identical(scale_size_date()$trans$name, "date")

expect_equal(scale_colour_grey()$palette(3),
  grDevices::grey.colors(3, start = 0.2, end = 0.8))
expect_equal(scale_fill_grey(start = 0, end = 1)$palette(2),
  grDevices::grey.colors(2, start = 0, end = 1))
expect_equal(scale_linetype()$palette(2), c("solid", "22"))
expect_error(scale_linetype_continuous(), "continuous variable")
expect_true(inherits(scale_linetype_identity(), "ScaleDiscreteIdentity"))

x_date <- scale_x_date(date_breaks = "1 week", date_minor_breaks = "1 day",
  date_labels = "%Y-%m-%d")
expect_true(inherits(x_date, "ScaleContinuousDate"))
expect_identical(x_date$trans$name, "date")
expect_identical(x_date$aesthetics, c("x", "xmin", "xmax", "xend"))
dates <- as.Date(c("2020-01-01", "2020-01-31"))
expect_equal(x_date$breaks(dates), seq(dates[1], dates[2], by = "1 week"))
expect_equal(x_date$minor_breaks(dates), seq(dates[1], dates[2], by = "1 day"))
expect_identical(x_date$labels(as.Date("2020-01-02")), "2020-01-02")
expect_true(inherits(scale_y_date(), "ScaleContinuousDate"))
expect_identical(scale_y_date()$aesthetics, c("y", "ymin", "ymax", "yend"))

times <- as.POSIXct(c("2020-01-01 00:00:00", "2020-01-05 00:00:00"), tz = "UTC")
x_datetime <- scale_x_datetime(breaks = "2 days", minor_breaks = "12 hours")
expect_true(inherits(x_datetime, "ScaleContinuousDatetime"))
expect_identical(x_datetime$trans$name, "time")
expect_equal(x_datetime$breaks(times), seq(times[1], times[2], by = "2 days"))
expect_equal(x_datetime$minor_breaks(times), seq(times[1], times[2], by = "12 hours"))
expect_true(inherits(scale_y_datetime(), "ScaleContinuousDatetime"))
expect_identical(scale_y_datetime()$aesthetics, c("y", "ymin", "ymax", "yend"))

date_plot <- ggplot(data.frame(x = dates, y = 1:2), aes(x, y)) +
  geom_point() + scale_x_date(date_labels = "%Y")
built <- ggplot_build(date_plot)
expect_true(is.numeric(built$data[[1]]$x))
expect_identical(built$panel$x_scales[[1]]$labels(dates), c("2020", "2020"))
