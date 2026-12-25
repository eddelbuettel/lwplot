# Grob for axes
#
# @param position of ticks
# @param labels at ticks
# @param position of axis (top, bottom, left or right)
# @param range of data values
guide_axis <- function(at, labels, position = "right", theme) {
  if (length(at) == 0)
    return(zeroGrob())

  at <- unit(at, "native")
  position <- match.arg(position, c("top", "bottom", "right", "left"))

  zero <- unit(0, "npc")
  one <- unit(1, "npc")

  tick_length <- theme_unit_value(theme, switch(position,
    top = c("axis.ticks.length.x.top", "axis.ticks.length.x", "axis.ticks.length"),
    bottom = c("axis.ticks.length.x.bottom", "axis.ticks.length.x", "axis.ticks.length"),
    left = c("axis.ticks.length.y.left", "axis.ticks.length.y", "axis.ticks.length"),
    right = c("axis.ticks.length.y.right", "axis.ticks.length.y", "axis.ticks.length")
  ))
  label_render <- switch(position,
    top = theme_element_name(theme, c("axis.text.x.top", "axis.text.x", "axis.text")),
    bottom = theme_element_name(theme, c("axis.text.x.bottom", "axis.text.x", "axis.text")),
    left = theme_element_name(theme, c("axis.text.y.left", "axis.text.y", "axis.text")),
    right = theme_element_name(theme, c("axis.text.y.right", "axis.text.y", "axis.text"))
  )
  line_render <- switch(position,
    top = theme_element_name(theme, c("axis.line.x.top", "axis.line.x", "axis.line")),
    bottom = theme_element_name(theme, c("axis.line.x.bottom", "axis.line.x", "axis.line")),
    left = theme_element_name(theme, c("axis.line.y.left", "axis.line.y", "axis.line")),
    right = theme_element_name(theme, c("axis.line.y.right", "axis.line.y", "axis.line"))
  )
  ticks_render <- switch(position,
    top = theme_element_name(theme, c("axis.ticks.x.top", "axis.ticks.x", "axis.ticks")),
    bottom = theme_element_name(theme, c("axis.ticks.x.bottom", "axis.ticks.x", "axis.ticks")),
    left = theme_element_name(theme, c("axis.ticks.y.left", "axis.ticks.y", "axis.ticks")),
    right = theme_element_name(theme, c("axis.ticks.y.right", "axis.ticks.y", "axis.ticks"))
  )

  label_x <- switch(position,
    top = ,
    bottom = at,
    right = tick_length,
    left = one - tick_length
  )
  label_y <- switch(position,
    top = tick_length,
    bottom = one - tick_length,
    right = ,
    left = at
  )

  if (is.list(labels)) {
    if (any(sapply(labels, is.language))) {
      labels <- do.call(expression, labels)
    } else {
      labels <- unlist(labels)
    }
  }

  labels <- switch(position,
    top = ,
    bottom = element_render(theme, label_render, labels, x = label_x, expand_y = TRUE),
    right = ,
    left =  element_render(theme, label_render, labels, y = label_y, expand_x = TRUE))

  line <- switch(position,
    top =    element_render(theme, line_render, c(0, 1), c(0, 0), id.lengths = 2),
    bottom = element_render(theme, line_render, c(0, 1), c(1, 1), id.lengths = 2),
    right =  element_render(theme, line_render, c(0, 0), c(0, 1), id.lengths = 2),
    left =   element_render(theme, line_render, c(1, 1), c(0, 1), id.lengths = 2)
  )

  nticks <- length(at)

  ticks <- switch(position,
    top = element_render(theme, ticks_render,
      x          = rep(at, each = 2),
      y          = rep(unit.c(zero, tick_length), nticks),
      id.lengths = rep(2, nticks)),
    bottom = element_render(theme, ticks_render,
      x          = rep(at, each = 2),
      y          = rep(unit.c(one - tick_length, one), nticks),
      id.lengths = rep(2, nticks)),
    right = element_render(theme, ticks_render,
      x          = rep(unit.c(zero, tick_length), nticks),
      y          = rep(at, each = 2),
      id.lengths = rep(2, nticks)),
    left = element_render(theme, ticks_render,
      x          = rep(unit.c(one - tick_length, one), nticks),
      y          = rep(at, each = 2),
      id.lengths = rep(2, nticks))
  )

  # Create the gtable for the ticks + labels
  gt <- switch(position,
    top    = gtable_col("axis",
      grobs   = list(labels, ticks),
      width   = one,
      heights = unit.c(grobHeight(labels), tick_length)
    ),
    bottom = gtable_col("axis",
      grobs   = list(ticks, labels),
      width   = one,
      heights = unit.c(tick_length, grobHeight(labels))
    ),
    right  = gtable_row("axis",
      grobs   = list(ticks, labels),
      widths  = unit.c(tick_length, grobWidth(labels)),
      height  = one
    ),
    left   = gtable_row("axis",
      grobs   = list(labels, ticks),
      widths  = unit.c(grobWidth(labels), tick_length),
      height  = one
    )
  )

  # Viewport for justifying the axis grob
  justvp <- switch(position,
    top    = viewport(y = 0, just = "bottom", height = gtable_height(gt)),
    bottom = viewport(y = 1, just = "top",    height = gtable_height(gt)),
    right  = viewport(x = 0, just = "left",   width  = gtable_width(gt)),
    left   = viewport(x = 1, just = "right",  width  = gtable_width(gt))
  )

  absoluteGrob(
    gList(line, gt),
    width = gtable_width(gt),
    height = gtable_height(gt),
    vp = justvp
  )
}
