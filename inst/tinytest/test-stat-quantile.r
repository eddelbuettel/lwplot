library(tinytest)
library(lwplot)

if (!requireNamespace("quantreg", quietly = TRUE)) exit_file("No 'quantreg' package")

data <- data.frame(x = 0:10, y = 1 + 2 * (0:10), group = -1, weight = 1)
grid <- data.frame(x = c(0, 0.5, 1))
predicted <- lwplot:::quant_pred(0.5, data = data, method = quantreg::rq,
  formula = y ~ x, weight = data$weight, grid = grid, method.args = list())
expect_identical(names(predicted), c("x", "y", "quantile", "group"))
expect_equal(predicted$y, 1 + 2 * predicted$x)
expect_identical(predicted$quantile, rep(0.5, 3))
expect_identical(predicted$group, rep("-1-0.5", 3))

plot <- ggplot(data, aes(x, y)) +
  stat_quantile(formula = y ~ x, quantiles = c(0.25, 0.5, 0.75))
built <- suppressWarnings(layer_data(plot))
expect_equal(nrow(built), 300)
expect_identical(sort(unique(built$quantile)), c(0.25, 0.5, 0.75))
expect_equal(built$y, 1 + 2 * built$x, tolerance = 1e-6)
expect_identical(length(unique(built$group)), 3L)
