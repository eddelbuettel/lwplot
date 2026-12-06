library(tinytest)
library(lwplot)

store <- lwplot:::.plot_store()
expect_null(store$get())
plot <- ggplot(data.frame(x = 1:2, y = 1:2), aes(x, y)) + geom_point()
store$set(plot)
expect_identical(store$get(), plot)
store$set(NULL)
expect_null(store$get())

local({
  old <- last_plot()
  on.exit(lwplot:::set_last_plot(old), add = TRUE)
  lwplot:::set_last_plot(plot)
  expect_identical(last_plot(), plot)
  lwplot:::set_last_plot(NULL)
  expect_null(last_plot())
})
