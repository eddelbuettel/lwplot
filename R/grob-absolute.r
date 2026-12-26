#' Absolute grob
#'
#' This grob has fixed dimensions and position.
#'
#' It's still experimental
#'
#' @keywords internal
absoluteGrob <- function(grob, width = NULL, height = NULL,
  xmin = NULL, ymin = NULL, vp = NULL) {

  gTree(
    children = grob,
    width = width, height = height,
    xmin = xmin, ymin = ymin,
    vp = vp, cl = c("lwplot_absoluteGrob", "absoluteGrob")
  )
}

#' @export
#' @method grobHeight lwplot_absoluteGrob
grobHeight.lwplot_absoluteGrob <- function(x) {
  x$height %||% grobHeight(x$children)
}
#' @export
#' @method grobWidth lwplot_absoluteGrob
grobWidth.lwplot_absoluteGrob <- function(x) {
  x$width %||%  grobWidth(x$children)
}

#' @export
#' @method grobX lwplot_absoluteGrob
grobX.lwplot_absoluteGrob <- function(x, theta) {
  if (!is.null(x$xmin) && theta == "west") return(x$xmin)
  grobX(x$children, theta)
}
#' @export
#' @method grobY lwplot_absoluteGrob
grobY.lwplot_absoluteGrob <- function(x, theta) {
  if (!is.null(x$ymin) && theta == "south") return(x$ymin)
  grobY(x$children, theta)
}

#' @export
#' @method grid.draw lwplot_absoluteGrob
grid.draw.lwplot_absoluteGrob <- function(x, recording = TRUE) {
  NextMethod()
}
