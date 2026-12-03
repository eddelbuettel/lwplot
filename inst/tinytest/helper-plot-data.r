# Transform the data as the coordinate system does
cdata <- function(plot) {
  built <- ggplot_build(plot)

  lapply(built$data, function(d) {
    groups <- split(d, d$PANEL)
    out <- lapply(groups, function(panel_data) {
      scales <- lwplot:::panel_scales(built$panel, panel_data$PANEL[1])
      details <- plot$coordinates$train(scales)
      plot$coordinates$transform(panel_data, details)
    })
    out <- do.call(rbind, out)
    rownames(out) <- NULL
    out
  })
}

pranges <- function(plot) {
  panels <- ggplot_build(plot)$panel

  x_ranges <- lapply(panels$x_scales, function(scale) scale$get_limits())
  y_ranges <- lapply(panels$y_scales, function(scale) scale$get_limits())


  npscales <- plot$scales$non_position_scales()
  npranges <- lapply(npscales$scales$scales, function(scale) scale$get_limits())


  c(list(x = x_ranges, y = y_ranges), npranges)
}
