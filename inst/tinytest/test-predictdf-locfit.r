library(tinytest)
library(lwplot)

if (!requireNamespace("locfit", quietly = TRUE)) exit_file("No 'locfit' package")

df <- data.frame(x = 1:12, y = c(1, 2, 1.5, 3, 4, 3.5, 5, 6, 5.5, 7, 8, 7.5))
model <- locfit::locfit(y ~ x, data = df)
xseq <- seq(1, 12, length.out = 7)

point <- lwplot:::predictdf(model, xseq, se = FALSE, level = 0.95)
expect_identical(names(point), c("x", "y"))
expect_equal(point$x, xseq)
expect_equal(point$y, as.vector(stats::predict(model,
  newdata = data.frame(x = xseq), se.fit = FALSE)))

interval <- lwplot:::predictdf(model, xseq, se = TRUE, level = 0.95)
expect_identical(names(interval), c("x", "y", "ymin", "ymax", "se"))
expect_equal(interval$x, xseq)
expect_equal(interval$y, point$y)
expect_true(all(interval$se >= 0))
expect_true(all(interval$ymin <= interval$y))
expect_true(all(interval$ymax >= interval$y))
expect_equal(interval$ymin, interval$y - interval$se)
expect_equal(interval$ymax, interval$y + interval$se)
