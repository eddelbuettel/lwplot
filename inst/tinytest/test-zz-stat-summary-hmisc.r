library(tinytest)
library(lwplot)

if (!requireNamespace("Hmisc", quietly = TRUE)) exit_file("No 'Hmisc' package")

x <- 1:20
normal <- mean_cl_normal(x)
expect_identical(names(normal), c("y", "ymin", "ymax"))
expect_equal(normal$y, mean(x))
expect_true(normal$ymin < normal$y)
expect_true(normal$ymax > normal$y)

sdl <- mean_sdl(x)
expect_identical(names(sdl), c("y", "ymin", "ymax"))
expect_equal(sdl$y, mean(x))
expect_equal(sdl$ymin, mean(x) - 2 * stats::sd(x))
expect_equal(sdl$ymax, mean(x) + 2 * stats::sd(x))

median_interval <- median_hilow(x)
expect_identical(names(median_interval), c("y", "ymin", "ymax"))
expect_equal(median_interval$y, stats::median(x))
expect_true(median_interval$ymin <= median_interval$y)
expect_true(median_interval$ymax >= median_interval$y)

set.seed(42)
boot <- mean_cl_boot(x)
expect_identical(names(boot), c("y", "ymin", "ymax"))
expect_equal(boot$y, mean(x))
expect_true(boot$ymin <= boot$y)
expect_true(boot$ymax >= boot$y)

se <- 2 * sqrt(stats::var(c(1, 2, 3)) / 3)
expect_equal(mean_se(c(1, 2, 3, NA), mult = 2),
  data.frame(y = 2, ymin = 2 - se, ymax = 2 + se))
expect_equal(mean_se(c(1, 2, 3)),
  data.frame(y = 2, ymin = 2 - se / 2, ymax = 2 + se / 2))
