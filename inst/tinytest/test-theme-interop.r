library(tinytest)
library(lwplot)

rect_positional <- element_rect("fill", "colour", 0.5, "dashed")
expect_identical(rect_positional$linetype, "dashed")
expect_null(rect_positional$linewidth)
line_positional <- element_line("colour", 0.5, "dashed", "round")
expect_identical(line_positional$linetype, "dashed")
expect_identical(line_positional$lineend, "round")
expect_null(line_positional$linewidth)

line_width <- element_line(linewidth = 3)
rect_width <- element_rect(linewidth = 3)
expect_null(line_width$size)
expect_null(rect_width$size)
expect_identical(line_width$linewidth, 3)
expect_identical(rect_width$linewidth, 3)

rect_grob <- element_grob(element_rect(linewidth = 2), width = 3)
expect_identical(as.character(rect_grob$width), "3npc")
expect_equal(rect_grob$gp$lwd, 2 * .pt)

size_child <- lwplot:::combine_elements(element_line(size = 2), element_line(linewidth = 3))
width_child <- lwplot:::combine_elements(element_line(linewidth = 2), element_line(size = 3))
expect_identical(size_child$size, 2)
expect_null(size_child$linewidth)
expect_identical(width_child$linewidth, 2)
expect_null(width_child$size)
rel_size_child <- lwplot:::combine_elements(element_line(size = rel(2)), element_line(linewidth = 3))
rel_width_child <- lwplot:::combine_elements(element_line(linewidth = rel(2)), element_line(size = 3))
expect_identical(rel_size_child$size, 6)
expect_null(rel_size_child$linewidth)
expect_identical(rel_width_child$linewidth, 6)
expect_null(rel_width_child$size)

width_theme <- theme_grey() + theme(axis.line = element_line(linewidth = 3))
size_theme <- theme_grey() + theme(axis.line = element_line(size = 3))
expect_identical(calc_element("axis.line", width_theme)$linewidth, 3)
expect_null(calc_element("axis.line", width_theme)$size)
expect_identical(calc_element("axis.line", size_theme)$size, 3)
expect_null(calc_element("axis.line", size_theme)$linewidth)

blank_theme <- theme_grey() + theme(
  axis.text = element_blank(),
  axis.text.x = element_text(colour = "red", inherit.blank = FALSE)
)
blank_calculated <- calc_element("axis.text.x", blank_theme)
expect_identical(blank_calculated$colour, "red")
expect_false(inherits(blank_calculated, "element_blank"))
expect_identical(blank_calculated$size, 11)

spacing_theme <- theme(
  panel.spacing = grid::unit(9, "pt"),
  panel.spacing.x = grid::unit(3, "pt")
)
expect_identical(spacing_theme$panel.margin, grid::unit(9, "pt"))
expect_identical(spacing_theme$panel.margin.x, grid::unit(3, "pt"))
expect_null(spacing_theme$panel.spacing)
expect_null(spacing_theme$panel.spacing.x)

native_without_labels <- ggplot(data.frame(x = 1:2, y = 1:2), aes(x, y)) +
  geom_point()
native_gtable <- ggplot_gtable(ggplot_build(native_without_labels))
expect_false("subtitle" %in% native_gtable$layout$name)
expect_false("caption" %in% native_gtable$layout$name)

if (requireNamespace("ggplot2", quietly = TRUE)) {
  foreign_partial <- ggplot2::theme(
    text = ggplot2::element_text(colour = "red")
  )
  normalized <- lwplot:::normalize_theme(foreign_partial)
  expect_inherits(normalized, "lwplot_theme")
  expect_identical(normalized$text$colour, "red")
  expect_null(normalized$text$size)
  expect_false(any(vapply(normalized, function(x) inherits(x, "S7_object"), logical(1))))

  custom <- ggplot2::theme(
    foo = ggplot2::element_text(colour = "blue"),
    validate = FALSE
  )
  custom_normalized <- lwplot:::normalize_theme(custom)
  expect_inherits(custom_normalized$foo, "element_text")
  expect_identical(custom_normalized$foo$colour, "blue")
  expect_false(inherits(custom_normalized$foo, "S7_object"))

  extra <- ggplot2::theme(
    line = ggplot2::element_line(
      linejoin = "mitre", arrow = grid::arrow(), arrow.fill = "red"
    ),
    validate = FALSE
  )
  extra_normalized <- lwplot:::normalize_theme(extra)
  expect_identical(extra_normalized$line$linejoin, "mitre")
  expect_true(inherits(extra_normalized$line$arrow, "arrow"))
  expect_identical(extra_normalized$line$arrow.fill, "red")
  expect_false(inherits(extra_normalized$line, "S7_object"))

  foreign_positions <- ggplot2::theme(
    axis.text.x.bottom = ggplot2::element_text(colour = "blue"),
    axis.title.y.left = ggplot2::element_text(colour = "green"),
    axis.ticks.length.x.bottom = grid::unit(7, "pt"),
    panel.spacing = grid::unit(9, "pt"),
    plot.subtitle = ggplot2::element_text(colour = "brown"),
    plot.caption = ggplot2::element_text(colour = "pink")
  )
  positions_normalized <- lwplot:::normalize_theme(foreign_positions)
  expect_identical(positions_normalized$axis.text.x.bottom$colour, "blue")
  expect_identical(positions_normalized$axis.title.y.left$colour, "green")
  expect_identical(positions_normalized$axis.ticks.length.x.bottom, grid::unit(7, "pt"))
  expect_identical(positions_normalized$panel.margin, grid::unit(9, "pt"))
  expect_identical(positions_normalized$plot.subtitle$colour, "brown")
  expect_identical(positions_normalized$plot.caption$colour, "pink")

  void_normalized <- lwplot:::normalize_theme(ggplot2::theme_void())
  blank_override <- lwplot:::normalize_theme(ggplot2::theme(
    axis.text.x = ggplot2::element_text(colour = "blue", inherit.blank = FALSE)
  ))
  foreign_blank <- calc_element("axis.text.x", void_normalized + blank_override)
  expect_identical(foreign_blank$colour, "blue")
  expect_false(inherits(foreign_blank, "element_blank"))
  expect_identical(foreign_blank$size, 11)

  grey_normalized <- lwplot:::normalize_theme(ggplot2::theme_grey())
  expect_identical(calc_element("axis.text.x", grey_normalized)$size, 8.8)
  expect_identical(calc_element("plot.title", grey_normalized)$size, 13.2)

  d <- data.frame(x = 1:6, y = 1:6, f = rep(c("a", "b"), each = 3))
  for (theme_name in c("theme_grey", "theme_minimal", "theme_void")) {
    foreign <- getExportedValue("ggplot2", theme_name)()
    p <- lwplot::ggplot(d, lwplot::aes(x, y)) +
      lwplot::geom_point() + lwplot::facet_wrap(~f) +
      lwplot::as_lwplot_theme(foreign) +
      lwplot::labs(title = "Title", subtitle = "Subtitle", caption = "Caption")
    built <- lwplot::ggplot_build(p)
    expect_true(is.list(built))
    rendered <- lwplot::ggplot_gtable(built)
    expect_inherits(rendered, "gtable")
    expect_true(all(c("title", "subtitle", "caption") %in% rendered$layout$name))
  }

  positioned <- lwplot::ggplot(d, lwplot::aes(x, y)) +
    lwplot::geom_point() + lwplot::facet_grid(f ~ .) +
    lwplot::as_lwplot_theme(foreign_positions) +
    lwplot::labs(title = "Title", subtitle = "Subtitle", caption = "Caption")
  positioned_built <- lwplot::ggplot_build(positioned)
  expect_true(is.list(positioned_built))
  expect_inherits(lwplot::ggplot_gtable(positioned_built), "gtable")

  native_plot <- lwplot::ggplot(d, lwplot::aes(x, y)) + lwplot::geom_point()
  foreign_plot <- ggplot2::ggplot(d, ggplot2::aes(x, y)) + ggplot2::geom_point()
  native_partial <- theme(text = element_text(colour = "red"))
  native_foreign_plot <- native_plot + lwplot::as_lwplot_theme(foreign_partial)
  expect_inherits(native_foreign_plot$theme, "lwplot_theme")
  expect_inherits(native_foreign_plot$theme$text, "element_text")
  expect_identical(native_foreign_plot$theme$text$colour, "red")

  foreign_native_plot <- foreign_plot + lwplot::as_ggplot2_theme(native_partial)
  expect_false(inherits(foreign_native_plot$theme, "lwplot_theme"))
  expect_identical(foreign_native_plot$theme$text$colour, "red")
  expect_inherits(foreign_native_plot$theme$text, "ggplot2::element_text")

  expect_inherits(native_partial + lwplot::as_lwplot_theme(foreign_partial), "lwplot_theme")
  expect_inherits(lwplot::as_lwplot_theme(foreign_partial) + native_partial, "lwplot_theme")
  modern_combined <- foreign_partial + foreign_partial
  expect_false(inherits(modern_combined, "lwplot_theme"))
}

if (requireNamespace("tinythemes", quietly = TRUE)) {
  open_theme_test_device <- function() {
    cairo_available <- isTRUE(capabilities("cairo")) &&
      exists("cairo_pdf", envir = asNamespace("grDevices"), inherits = FALSE)
    if (cairo_available) {
      grDevices::cairo_pdf(nullfile())
    } else {
      grDevices::pdf(nullfile())
    }
    invisible(cairo_available)
  }
  cairo_available <- open_theme_test_device()
  on.exit(grDevices::dev.off(), add = TRUE)
  tiny <- tinythemes::theme_ipsum_rc()
  tiny_normalized <- lwplot:::normalize_theme(tiny)
  expect_inherits(tiny_normalized, "lwplot_theme")
  expect_true(grid::is.unit(tiny_normalized$panel.margin))
  expect_false(any(vapply(tiny_normalized, function(x) inherits(x, "S7_object"), logical(1))))
  d <- data.frame(x = 1:4, y = 1:4, f = rep(c("a", "b"), each = 2))
  p <- lwplot::ggplot(d, lwplot::aes(x, y)) +
    lwplot::geom_point() + lwplot::facet_wrap(~f) + lwplot::as_lwplot_theme(tiny) +
    lwplot::labs(title = "Title", subtitle = "Subtitle", caption = "Caption")
  built <- lwplot::ggplot_build(p)
  expect_true(is.list(built))
  rendered <- lwplot::ggplot_gtable(built)
  expect_inherits(rendered, "gtable")
  expect_true(all(c("title", "subtitle", "caption") %in% rendered$layout$name))

  colour_data <- data.frame(
    x = 1:4, y = 1:4, group = factor(rep(c("a", "b"), each = 2))
  )
  colour_plot <- lwplot::ggplot(colour_data, lwplot::aes(x, y, colour = group)) +
    lwplot::geom_point() + lwplot::as_lwplot_theme(tiny)
  colour_rendered <- lwplot::ggplot_gtable(lwplot::ggplot_build(colour_plot))
  expect_inherits(colour_rendered, "gtable")
  if (cairo_available) {
    expect_silent(grid::grid.draw(rendered))
    expect_silent(grid::grid.draw(colour_rendered))
  }
}
