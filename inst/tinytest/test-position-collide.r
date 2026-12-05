library(tinytest)
library(lwplot)

one <- data.frame(x = 1, y = 2)
expect_identical(lwplot:::pos_stack(one, NULL), one)
stacked <- lwplot:::pos_stack(data.frame(x = c(1, 1), y = c(1, 3)), NULL)
expect_equal(stacked$ymin, c(0, 1))
expect_equal(stacked$ymax, c(1, 4))
expect_equal(stacked$y, c(1, 4))
missing_y <- lwplot:::pos_stack(data.frame(x = c(1, 1), y = c(1, NA)), NULL)
expect_equal(missing_y$ymax, c(1, 1))
missing_x <- lwplot:::pos_stack(data.frame(x = c(NA, NA), y = c(1, 3)), NULL)
expect_true(all(is.na(missing_x$ymin)))
expect_true(all(is.na(missing_x$ymax)))
filled <- lwplot:::pos_fill(data.frame(x = c(1, 1), y = c(1, 3)), NULL)
expect_equal(filled$ymin, c(0, 0.25))
expect_equal(filled$ymax, c(0.25, 1))
expect_equal(filled$y, c(0.25, 1))

expect_identical(lwplot:::pos_dodge(data.frame(x = 1, y = 2, group = 1), 0.9),
  data.frame(x = 1, y = 2, group = 1))
groups <- data.frame(x = rep(1, 3), y = 1:3, group = c(2, 4, 9))
dodged_points <- lwplot:::pos_dodge(groups, 0.9)
expect_equal(dodged_points$x, c(0.7, 1, 1.3))
expect_equal(dodged_points$xmax - dodged_points$xmin, rep(0, 3))
intervals <- transform(groups, xmin = x - 0.45, xmax = x + 0.45)
dodged_intervals <- lwplot:::pos_dodge(intervals, 0.9)
expect_equal(dodged_intervals$x, c(0.7, 1, 1.3))
expect_equal(dodged_intervals$xmax - dodged_intervals$xmin, rep(0.3, 3))

collided <- lwplot:::collide(data.frame(x = c(1, 1), y = c(1, 3)),
  width = 0.5, name = "test", strategy = lwplot:::pos_stack)
expect_equal(collided$xmin, c(0.75, 0.75))
expect_equal(collided$xmax, c(1.25, 1.25))
expect_equal(collided$y, c(1, 4))
unordered <- data.frame(x = c(2, 1), y = c(2, 1),
  xmin = c(1.5, 0.5), xmax = c(2.5, 1.5))
ordered <- lwplot:::collide(unordered, width = NULL, name = "test",
  strategy = lwplot:::pos_stack)
expect_equal(ordered$xmin, c(0.5, 1.5))
expect_warning(lwplot:::collide(
  data.frame(x = c(0.5, 1), y = c(1, 1), xmin = c(0, 0.5), xmax = c(1, 1.5)),
  width = NULL, name = "test", strategy = lwplot:::pos_stack),
  "non-overlapping x intervals")

ymax_data <- data.frame(x = c(1, 1), ymax = c(1, 2), group = 1:2)
ymax_out <- lwplot:::collide(ymax_data, width = 0.9, name = "test",
  strategy = lwplot:::pos_dodge)
expect_equal(ymax_out$ymax, c(1, 2))
expect_error(lwplot:::collide(data.frame(x = 1), width = 1,
  name = "test", strategy = lwplot:::pos_stack), "Neither y nor ymax")

public_data <- data.frame(x = c("a", "a"), y = c(1, 3), group = c("g1", "g2"))
stack_plot <- ggplot(public_data, aes(x, y, group = group)) +
  geom_bar(stat = "identity", position = position_stack())
stack_data <- layer_data(stack_plot)
expect_equal(stack_data$ymax, c(1, 4))
fill_plot <- ggplot(public_data, aes(x, y, group = group)) +
  geom_bar(stat = "identity", position = position_fill())
fill_data <- layer_data(fill_plot)
expect_equal(fill_data$ymax, c(0.25, 1))
dodge_plot <- ggplot(public_data, aes(x, y, group = group)) +
  geom_bar(stat = "identity", position = position_dodge(width = 0.9))
dodge_data <- layer_data(dodge_plot)
expect_equal(dodge_data$x, c(0.775, 1.225))
