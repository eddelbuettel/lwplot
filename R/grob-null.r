#' The zero grob draws nothing and has zero size.
#'
#' @keywords internal
#' @export
zeroGrob <- function() .zeroGrob

.zeroGrob <- grob(cl = c("lwplot_zeroGrob", "zeroGrob"), name = "NULL")
#' @export
#' @method widthDetails lwplot_zeroGrob
widthDetails.lwplot_zeroGrob <- function(x) unit(0, "cm")
#' @export
#' @method heightDetails lwplot_zeroGrob
heightDetails.lwplot_zeroGrob <- function(x) unit(0, "cm")
#' @export
#' @method grobWidth lwplot_zeroGrob
grobWidth.lwplot_zeroGrob <- function(x) unit(0, "cm")
#' @export
#' @method grobHeight lwplot_zeroGrob
grobHeight.lwplot_zeroGrob <- function(x) unit(0, "cm")
#' @export
#' @method drawDetails lwplot_zeroGrob
drawDetails.lwplot_zeroGrob <- function(x, recording) {}

is.zero <- function(x) is.null(x) || inherits(x, "zeroGrob")
