#' Facet specification.
#'
#' Create new facetting specification.  For internal use only.
#'
#' @param ... object fields
#' @param shrink shrink scales to fit output of statistics, not raw data
#' @keywords internal
#' @export
facet <- function(..., shrink = TRUE, subclass = c()) {
  structure(list(..., shrink = shrink),
            class = c("lwplot_facet", subclass, "facet"))
}

#' Is this object a facetting specification?
#'
#' @param x object to test
#' @keywords internal
#' @export
is.facet <- function(x) inherits(x, "facet")


# Figure out layout from data from plot and all layers.
#
# This creates the layout data frame which maps from data values to
# panel coordinates: ROW, COL and PANEL. It also records the panels that
# contribute to each x and y scale.
#
# @param data a list of data frames (one for the plot and one for each
#   layer)
lwplot_facet_train_layout <- function(facet, data)
  UseMethod("lwplot_facet_train_layout")

facet_train_layout <- lwplot_facet_train_layout

lwplot_facet_map_layout <- function(facet, data, layout)
  UseMethod("lwplot_facet_map_layout")

facet_map_layout <- lwplot_facet_map_layout

lwplot_facet_render <- function(facet, panel, coord, theme, geom_grobs)
  UseMethod("lwplot_facet_render")

facet_render <- lwplot_facet_render

lwplot_facet_strips <- function(facet, panel, theme)
  UseMethod("lwplot_facet_strips")

facet_strips <- lwplot_facet_strips

lwplot_facet_panels <- function(facet, panel, coord, theme, geom_grobs)
  UseMethod("lwplot_facet_panels")

facet_panels <- lwplot_facet_panels

lwplot_facet_axes <- function(facet, panel, coord, theme)
  UseMethod("lwplot_facet_axes")

facet_axes <- lwplot_facet_axes

# Text description of facetting variables
lwplot_facet_vars <- function(facet)
  UseMethod("lwplot_facet_vars")

facet_vars <- lwplot_facet_vars


#' @export
format.lwplot_facet <- function(x, ...) {
  name <- paste(rev(class(x)), collapse = "_")

  paste(name, "(", facet_vars(x), ")", sep = "")
}

#' @export
print.lwplot_facet <- function(x, ...) {
  cat(format(x, ...), "\n")
}
