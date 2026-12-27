library(tinytest)
library(lwplot)

foreign_scale <- function(name, use_scale = FALSE) {
  caller <- new.env(parent = globalenv())
  if (use_scale) {
    f <- function(scale) getExportedValue("lwplot", scale)()
    environment(f) <- asNamespace("ggplot2")
    caller$find_scale <- f
    caller$scale <- name
    eval(quote(find_scale(scale)), caller)
  } else {
    f <- function(scale_name) getExportedValue("lwplot", scale_name)()
    environment(f) <- asNamespace("ggplot2")
    caller$find_scale <- f
    caller$scale_name <- name
    eval(quote(find_scale(scale_name)), caller)
  }
}

foreign_guide_name <- function(guide) {
  f <- function(guide) lwplot:::foreign_guide_name()
  environment(f) <- asNamespace("ggplot2")
  caller <- new.env(parent = globalenv())
  caller$validate_guide <- f
  caller$guide <- guide
  eval(quote(validate_guide(guide)), caller)
}

foreign_guide_constructor <- function(name, guide) {
  f <- function(guide, name) getExportedValue("lwplot", name)()
  environment(f) <- asNamespace("ggplot2")
  caller <- new.env(parent = globalenv())
  caller$validate_guide <- f
  caller$guide <- guide
  caller$name <- name
  eval(quote(validate_guide(guide, name)), caller)
}

if (requireNamespace("ggplot2", quietly = TRUE)) {
  scale_names <- c(
    "scale_alpha_continuous", "scale_alpha_discrete",
    "scale_colour_brewer", "scale_fill_brewer",
    "scale_colour_distiller", "scale_fill_distiller",
    "scale_x_log10", "scale_y_log10", "scale_x_reverse", "scale_y_reverse",
    "scale_x_sqrt", "scale_y_sqrt", "scale_x_date", "scale_y_date",
    "scale_x_datetime", "scale_y_datetime", "scale_x_discrete", "scale_y_discrete",
    "scale_colour_gradient", "scale_fill_gradient",
    "scale_colour_gradient2", "scale_fill_gradient2",
    "scale_colour_grey", "scale_fill_grey", "scale_colour_hue", "scale_fill_hue",
    "scale_colour_identity", "scale_fill_identity", "scale_shape_identity",
    "scale_linetype_identity", "scale_alpha_identity", "scale_size_identity",
    "scale_linetype_discrete", "scale_colour_manual", "scale_fill_manual",
    "scale_size_manual", "scale_shape_manual", "scale_linetype_manual",
    "scale_alpha_manual", "scale_shape", "scale_size_continuous",
    "scale_radius", "scale_size_discrete", "scale_size_area",
    "scale_size_datetime", "scale_size_date", "scale_colour_datetime",
    "scale_colour_date", "scale_fill_datetime", "scale_fill_date"
  )
  for (name in scale_names) {
    result <- suppressWarnings(foreign_scale(name))
    expect_true(inherits(result, "ggproto"))
    expect_false(inherits(result, "lwplot_ggproto"))
  }
  expect_false(inherits(foreign_scale("scale_x_sqrt", use_scale = TRUE), "lwplot_ggproto"))
  expect_false(inherits(foreign_scale("scale_colour_gradient", use_scale = TRUE), "lwplot_ggproto"))

  expect_identical(foreign_guide_name("legend"), "guide_legend")
  expect_identical(foreign_guide_name("colourbar"), "guide_colourbar")
  expect_identical(foreign_guide_name("colorbar"), "guide_colorbar")
  expect_null(foreign_guide_name("axis"))
  expect_false(inherits(foreign_guide_constructor("guide_legend", "legend"), "lwplot_ggproto"))
  expect_false(inherits(foreign_guide_constructor("guide_colourbar", "colourbar"), "lwplot_ggproto"))
  expect_false(inherits(foreign_guide_constructor("guide_colorbar", "colorbar"), "lwplot_ggproto"))
}
