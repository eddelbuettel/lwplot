library(tinytest)
library(lwplot)

se <- sqrt(stats::var(c(1, 2, 3)) / 3)
expect_equal(mean_se(c(1, 2, 3, NA)),
  data.frame(y = 2, ymin = 2 - se, ymax = 2 + se))
expect_equal(mean_se(c(1, 2, 3), mult = 2),
  data.frame(y = 2, ymin = 2 - 2 * se, ymax = 2 + 2 * se))

plot <- ggplot(mtcars, aes(cyl, mpg)) + stat_summary(fun.data = "mean_se")
built <- layer_data(plot)
expect_true(all(c("y", "ymin", "ymax") %in% names(built)))
expect_true(all(is.finite(built$y)))
expect_true(all(built$ymin <= built$y & built$ymax >= built$y))
