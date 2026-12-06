library(tinytest)
library(lwplot)

expect_true(lwplot:::is.zero(lwplot:::guide_axis(numeric(), character(), theme = theme_grey())))

local({
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  axis_theme <- theme_grey() +
    theme(axis.line.x = element_line(), axis.line.y = element_line())
  cases <- list(
    top = list("a", quote(b), "c"),
    bottom = list("a", "b", "c"),
    right = c("a", "b", "c"),
    left = c("a", "b", "c")
  )
  for (position in names(cases)) {
    axis <- lwplot:::guide_axis(c(0.25, 0.5, 0.75), cases[[position]],
      position = position, theme = axis_theme)
    expect_inherits(axis, "absoluteGrob", info = position)
    expect_equal(length(axis$children), 2, info = position)
    expect_inherits(axis$children[[1]], "polyline", info = position)
    expect_inherits(axis$children[[2]], "gtable", info = position)
    expect_equal(length(axis$children[[2]]$grobs), 2, info = position)
    expect_equal(nrow(axis$children[[2]]$layout), 2, info = position)
    expect_true(grid::is.unit(axis$width), info = position)
    expect_true(grid::is.unit(axis$height), info = position)
    expect_true(inherits(axis$vp, "viewport"), info = position)
  }
})

expect_error(lwplot:::guide_axis(0.5, "x", position = "invalid", theme = theme_grey()),
  "should be one of")
