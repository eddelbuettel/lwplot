library(tinytest)
library(lwplot)

vp <- grid::viewport(name = "dot-viewport")
gp <- grid::gpar(col = "red", fill = "blue")
stack <- suppressWarnings(lwplot:::dotstackGrob(
  x = 0.2, y = 0.3, dotdia = 0.1, default.units = "npc",
  stackaxis = "x", stackposition = 2, stackratio = 0.5,
  name = "dots", gp = gp, vp = vp
))
expect_inherits(stack, "lwplot_dotstackGrob")
expect_true(grid::is.unit(stack$x))
expect_true(grid::is.unit(stack$y))
expect_true(grid::is.unit(stack$dotdia))
expect_equal(as.numeric(stack$x), 0.2)
expect_equal(as.numeric(stack$y), 0.3)
expect_equal(as.numeric(stack$dotdia), 0.1)
expect_identical(stack$stackaxis, "x")
expect_identical(stack$stackposition, 2)
expect_identical(stack$stackratio, 0.5)
expect_identical(stack$name, "dots")
expect_identical(stack$gp$col, "red")
expect_identical(stack$gp$fill, "blue")
expect_identical(stack$vp, vp)

unit_x <- grid::unit(1, "cm")
unit_y <- grid::unit(2, "cm")
unit_dia <- grid::unit(0.5, "cm")
unit_stack <- suppressWarnings(lwplot:::dotstackGrob(
  x = unit_x, y = unit_y, dotdia = unit_dia
))
expect_identical(unit_stack$x, unit_x)
expect_identical(unit_stack$y, unit_y)
expect_identical(unit_stack$dotdia, unit_dia)
expect_warning(lwplot:::dotstackGrob(dotdia = grid::unit(1, "mm")),
  "Unit type of dotdia should be 'npc'")

local({
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  made_x <- lwplot:::makeContext.lwplot_dotstackGrob(stack)
  expect_inherits(made_x, "circle")
  expect_identical(made_x$name, "dots")
  expect_identical(made_x$gp$col, "red")
  expect_identical(made_x$gp$fill, "blue")
  expect_identical(made_x$vp, vp)

  xmm <- grid::convertX(stack$x, "mm", valueOnly = TRUE)
  ymm <- grid::convertY(stack$y, "mm", valueOnly = TRUE)
  diameter_y <- grid::convertY(stack$dotdia, "mm", valueOnly = TRUE)
  offset <- stack$stackposition * stack$stackratio + (1 - stack$stackratio) / 2
  expect_equal(as.numeric(made_x$x), xmm + diameter_y * offset)
  expect_equal(as.numeric(made_x$y), ymm)
  expect_equal(as.numeric(made_x$r), diameter_y / 2)

  stack_y <- suppressWarnings(lwplot:::dotstackGrob(
    x = stack$x, y = stack$y, dotdia = stack$dotdia, stackaxis = "y",
    stackposition = 2, stackratio = 0.5, name = "dots-y", gp = gp, vp = vp
  ))
  made_y <- lwplot:::makeContext.lwplot_dotstackGrob(stack_y)
  expect_inherits(made_y, "circle")
  expect_identical(made_y$name, "dots-y")
  diameter_x <- grid::convertX(stack_y$dotdia, "mm", valueOnly = TRUE)
  expect_equal(as.numeric(made_y$x), xmm)
  expect_equal(as.numeric(made_y$y), ymm + diameter_x * offset)
  expect_equal(as.numeric(made_y$r), diameter_x / 2)
  expect_identical(made_y$vp, vp)
})
