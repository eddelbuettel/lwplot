#' Create a colour palette from the ColorBrewer palettes (internal).
#'
#' @param type Character string giving the type of brewer palette to draw from.
#'   Either "seq" (sequential), "div" (diverging) or "qual" (qualitative).
#' @param palette Either the name of the brewer palette, or a number indicating
#'   which palette to use (sequentially indexed by type).
#' @param direction The direction of the colour ramp. Can be either 1 (forward)
#'   or -1 (reverse).
#' @return A palette function that, when called with a positive integer (the
#'   number of colours wanted), returns that many hex colours.
#' @keywords internal
brewer_pal <- function(type = "seq", palette = 1, direction = 1) {
  type <- match.arg(type, c("div", "qual", "seq"))
  palette <- resolve_brewer_palette(palette, type)
  pal <- brewer_palettes[[palette]]
  force(direction)
  fun <- function(n) {
    if (n < 3) {
      warning("minimal value for n is 3, returning requested palette with 3 different levels",
        call. = FALSE)
      n <- 3
    }
    idx <- round(seq(1, length(pal), length.out = n))
    pal <- pal[idx]
    if (direction == -1) pal <- rev(pal)
    pal
  }
  fun
}

#' @keywords internal
resolve_brewer_palette <- function(palette, type) {
  type <- match.arg(type, c("div", "qual", "seq"))
  if (is.character(palette)) {
    if (palette %in% names(brewer_palettes)) return(palette)
    warning("Unknown palette: ", palette, ". Using Greens", call. = FALSE)
    return("Greens")
  }
  seq_palettes <- c("Blues", "BuGn", "BuPu", "GnBu", "Greens", "Greys",
    "Oranges", "OrRd", "PuBu", "PuBuGn", "PuRd", "Purples", "RdPu", "Reds",
    "YlGn", "YlGnBu", "YlOrBr", "YlOrRd")
  div_palettes <- c("BrBG", "PiYG", "PRGn", "PuOr", "RdBu", "RdGy",
    "RdYlBu", "RdYlGn", "Spectral")
  qual_palettes <- c("Accent", "Dark2", "Paired", "Pastel1", "Pastel2",
    "Set1", "Set2", "Set3")
  palettes <- switch(type, seq = seq_palettes, div = div_palettes, qual = qual_palettes)
  if (is.numeric(palette) && palette >= 1 && palette <= length(palettes)) {
    return(palettes[palette])
  }
  warning("Unknown palette: ", palette, ". Using Greens", call. = FALSE)
  "Greens"
}

#' Sequential, diverging and qualitative colour scales from colorbrewer.org
#'
#' ColorBrewer provides sequential, diverging and qualitative colour schemes
#' which are particularly suited and tested to display discrete values (levels
#' of a factor) on a map. ggplot2 can use those colours in discrete scales. It
#' also allows to smoothly interpolate 6 colours from any palette to a
#' continuous scale (6 colours per palette gives nice gradients; more results in
#' more saturated colours which do not look as good). However, the original
#' colour schemes (particularly the qualitative ones) were not intended for this
#' and the perceptual result is left to the appreciation of the user.
#' See \url{http://colorbrewer2.org} for more information.
#'
#' @section Palettes:
#' The following palettes are available for use with these scales:
#' \describe{
#'   \item{Diverging}{BrBG, PiYG, PRGn, PuOr, RdBu, RdGy, RdYlBu, RdYlGn, Spectral}
#'   \item{Qualitative}{Accent, Dark2, Paired, Pastel1, Pastel2, Set1, Set2, Set3}
#'   \item{Sequential}{Blues, BuGn, BuPu, GnBu, Greens, Greys, Oranges,
#'      OrRd, PuBu, PuBuGn, PuRd, Purples, RdPu, Reds, YlGn, YlGnBu, YlOrBr, YlOrRd}
#' }
#'
#' @inheritParams brewer_pal
#' @inheritParams scale_colour_hue
#' @inheritParams scale_colour_gradient
#' @inheritParams gradient_n_pal
#' @seealso Other colour scales:
#'   \code{\link{scale_colour_gradient}},
#'   \code{\link{scale_colour_grey}},
#'   \code{\link{scale_colour_hue}}
#' @rdname scale_brewer
#' @export
#' @examples
#' dsamp <- diamonds[sample(nrow(diamonds), 1000), ]
#' (d <- ggplot(dsamp, aes(carat, price)) +
#'   geom_point(aes(colour = clarity)))
#'
#' # Change scale label
#' d + scale_colour_brewer()
#' d + scale_colour_brewer("Diamond\nclarity")
#'
#' # Select brewer palette to use
#' d + scale_colour_brewer(palette = "Greens")
#' d + scale_colour_brewer(palette = "Set1")
#'
#' \donttest{
#' # scale_fill_brewer works just the same as
#' # scale_colour_brewer but for fill colours
#' p <- ggplot(diamonds, aes(x = price, fill = cut)) +
#'   geom_histogram(position = "dodge", binwidth = 1000)
#' p + scale_fill_brewer()
#' # the order of colour can be reversed
#' p + scale_fill_brewer(direction = -1)
#' # the brewer scales look better on a darker background
#' p + scale_fill_brewer(direction = -1) + theme_dark()
#' }
#'
#' # Use distiller variant with continous data
#' v <- ggplot(faithfuld) +
#'   geom_tile(aes(waiting, eruptions, fill = density))
#' v
#' v + scale_fill_distiller()
#' v + scale_fill_distiller(palette = "Spectral")
scale_colour_brewer <- function(..., type = "seq", palette = 1, direction = 1) {
  .foreign_scale <- foreign_scale_name()
  if (!is.null(.foreign_scale)) {
    return(getExportedValue("ggplot2", .foreign_scale)())
  }
  discrete_scale("colour", "brewer", brewer_pal(type, palette, direction), ...)
}

#' @export
#' @rdname scale_brewer
scale_fill_brewer <- function(..., type = "seq", palette = 1, direction = 1) {
  .foreign_scale <- foreign_scale_name()
  if (!is.null(.foreign_scale)) {
    return(getExportedValue("ggplot2", .foreign_scale)())
  }
  discrete_scale("fill", "brewer", brewer_pal(type, palette, direction), ...)
}

#' @export
#' @rdname scale_brewer
scale_colour_distiller <- function(..., type = "seq", palette = 1, direction = -1, values = NULL, space = "Lab", na.value = "grey50", guide = "colourbar") {
  .foreign_scale <- foreign_scale_name()
  if (!is.null(.foreign_scale)) {
    return(getExportedValue("ggplot2", .foreign_scale)())
  }
  # warn about using a qualitative brewer palette to generate the gradient
  type <- match.arg(type, c("seq", "div", "qual"))
  if (type == "qual") {
    warning("Using a discrete colour palette in a continuous scale.\n  Consider using type = \"seq\" or type = \"div\" instead", call. = FALSE)
  }
  continuous_scale("colour", "distiller",
    gradient_n_pal(brewer_pal(type, palette, direction)(6), values, space), na.value = na.value, guide = guide, ...)
  # NB: 6 colours per palette gives nice gradients; more results in more saturated colours which do not look as good
}

#' @export
#' @rdname scale_brewer
scale_fill_distiller <- function(..., type = "seq", palette = 1, direction = -1, values = NULL, space = "Lab", na.value = "grey50", guide = "colourbar") {
  .foreign_scale <- foreign_scale_name()
  if (!is.null(.foreign_scale)) {
    return(getExportedValue("ggplot2", .foreign_scale)())
  }
  type <- match.arg(type, c("seq", "div", "qual"))
  if (type == "qual") {
    warning("Using a discrete colour palette in a continuous scale.\n  Consider using type = \"seq\" or type = \"div\" instead", call. = FALSE)
  }
  continuous_scale("fill", "distiller",
    gradient_n_pal(brewer_pal(type, palette, direction)(6), values, space), na.value = na.value, guide = guide, ...)
}

# icon.brewer <- function() {
#   rectGrob(c(0.1, 0.3, 0.5, 0.7, 0.9), width = 0.21,
#     gp = gpar(fill = brewer_pal(type = "div", palette = "PuOr")(5), col = NA)
#   )
# }
