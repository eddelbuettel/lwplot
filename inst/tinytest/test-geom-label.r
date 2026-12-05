library(tinytest)
library(lwplot)

df <- data.frame(x = c(1, 2), y = c(2, 1), label = c("a", "b"))
plot <- ggplot(df, aes(x, y, label = label)) +
  geom_label(nudge_x = 0.2, nudge_y = -0.1,
    hjust = "left", vjust = "top", colour = "blue", fill = "yellow")
expect_error(ggplot(df, aes(x, y, label = label)) +
  geom_label(position = position_identity(), nudge_x = 1),
  "either `position` or `nudge_x`/`nudge_y`")
position <- plot$layers[[1]]$position
expect_true(inherits(position, "PositionNudge"))
expect_identical(position$x, 0.2)
expect_identical(position$y, -0.1)
built <- layer_data(plot)
expect_equal(built$x, df$x + 0.2)
expect_equal(built$y, df$y - 0.1)

grob <- layer_grob(plot)[[1]]
expect_inherits(grob, "gTree")
expect_true(grepl("geom_label", grob$name))
expect_equal(length(grob$children), 2)
expect_inherits(grob$children[[1]], "labelgrob")
expect_identical(grob$children[[1]]$label, "a")
expect_equal(grob$children[[1]]$just, c(0, 1))
expect_identical(grob$children[[1]]$text.gp$col, "blue")
expect_identical(grob$children[[1]]$rect.gp$fill, alpha("yellow", NA))

parsed_plot <- ggplot(df, aes(x, y, label = label)) + geom_label(parse = TRUE)
parsed <- layer_grob(parsed_plot)[[1]]
expect_true(is.expression(parsed$children[[1]]$label))
expect_identical(as.character(parsed$children[[1]]$label), "a")

numeric_grob <- lwplot:::labelGrob("a", x = 0.2, y = 0.3, default.units = "npc")
expect_inherits(numeric_grob, "labelgrob")
expect_true(grid::is.unit(numeric_grob$x))
expect_true(grid::is.unit(numeric_grob$y))
expect_equal(as.numeric(numeric_grob$x), 0.2)
expect_equal(as.numeric(numeric_grob$y), 0.3)
unit_x <- grid::unit(2, "cm")
unit_y <- grid::unit(3, "cm")
unit_grob <- lwplot:::labelGrob("a", x = unit_x, y = unit_y,
  text.gp = grid::gpar(col = "red"))
expect_identical(unit_grob$text.gp$col, "red")
expect_identical(unit_grob$x, unit_x)
expect_identical(unit_grob$y, unit_y)
expect_error(lwplot:::labelGrob(c("a", "b")), "length\\(label\\)")

local({
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  label <- lwplot:::labelGrob("a", x = 0.2, y = 0.3,
    just = c(0, 1), padding = grid::unit(0.25, "lines"))
  made <- grid::makeContent(label)
  expect_inherits(made, "labelgrob")
  expect_equal(length(made$children), 2)
  expect_identical(made$children[[1]]$name, "box")
  expect_identical(made$children[[2]]$name, "text")
  expect_inherits(made$children[[1]], "roundrect")
  expect_inherits(made$children[[2]], "text")
  expect_equal(made$children[[2]]$x,
    label$x + 2 * (0.5 - 0) * label$padding)
  expect_equal(made$children[[2]]$y,
    label$y + 2 * (0.5 - 1) * label$padding)
})
