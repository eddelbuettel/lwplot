#' Theme element: blank.
#' This theme element draws nothing, and assigns no space
#'
#' @export
element_blank <- function() {
  structure(
    list(),
    class = c("lwplot_element_blank", "lwplot_element", "element_blank", "element")
  )
}

#' Theme element: rectangle.
#'
#' Most often used for backgrounds and borders.
#'
#' @param fill fill colour
#' @param colour border colour
#' @param size border size
#' @param linewidth border line width
#' @param linetype border linetype
#' @param color an alias for \code{colour}
#' @param inherit.blank Should the element inherit from the parent element if the
#'   parent is \code{element_blank()}?
#' @export
element_rect <- function(fill = NULL, colour = NULL, size = NULL,
  linetype = NULL, color = NULL, linewidth = NULL, inherit.blank = NULL) {

  if (!is.null(color))  colour <- color
  out <- list(fill = fill, colour = colour, size = size, linetype = linetype)
  if (!is.null(linewidth)) out$linewidth <- linewidth
  out <- structure(out, class = c("lwplot_element_rect", "lwplot_element", "element_rect", "element"))
  if (!is.null(inherit.blank)) attr(out, "inherit.blank") <- inherit.blank
  out
}

#' Theme element: line.
#'
#' @param colour line colour
#' @param size line size
#' @param linewidth line width
#' @param linetype line type
#' @param lineend line end
#' @param color an alias for \code{colour}
#' @param inherit.blank Should the element inherit from the parent element if the
#'   parent is \code{element_blank()}?
#' @export
element_line <- function(colour = NULL, size = NULL, linetype = NULL,
  lineend = NULL, color = NULL, linewidth = NULL, inherit.blank = NULL) {

  if (!is.null(color))  colour <- color
  out <- list(colour = colour, size = size, linetype = linetype, lineend = lineend)
  if (!is.null(linewidth)) out$linewidth <- linewidth
  out <- structure(out, class = c("lwplot_element_line", "lwplot_element", "element_line", "element"))
  if (!is.null(inherit.blank)) attr(out, "inherit.blank") <- inherit.blank
  out
}


#' Theme element: text.
#'
#' @param family font family
#' @param face font face ("plain", "italic", "bold", "bold.italic")
#' @param colour text colour
#' @param size text size (in pts)
#' @param hjust horizontal justification (in [0, 1])
#' @param vjust vertical justification (in [0, 1])
#' @param angle angle (in [0, 360])
#' @param lineheight line height
#' @param color an alias for \code{colour}
#' @param margin margins around the text. See \code{\link{margin}} for more
#'   details. When creating a theme, the margins should be placed on the
#'   side of the text facing towards the center of the plot.
#' @param debug If \code{TRUE}, aids visual debugging by drawing a solid
#'   rectangle behind the complete text area, and a point where each label
#'   is anchored.
#' @param inherit.blank Should the element inherit from the parent element if the
#'   parent is \code{element_blank()}?
#' @export
element_text <- function(family = NULL, face = NULL, colour = NULL,
  size = NULL, hjust = NULL, vjust = NULL, angle = NULL, lineheight = NULL,
  color = NULL, margin = NULL, debug = NULL, inherit.blank = NULL) {

  if (!is.null(color))  colour <- color
  out <- structure(
    list(family = family, face = face, colour = colour, size = size,
      hjust = hjust, vjust = vjust, angle = angle, lineheight = lineheight,
      margin = margin, debug = debug),
    class = c("lwplot_element_text", "lwplot_element", "element_text", "element")
  )
  if (!is.null(inherit.blank)) attr(out, "inherit.blank") <- inherit.blank
  out
}


#' @export
print.lwplot_element <- function(x, ...) utils::str(x)


#' Relative sizing for theme elements
#'
#' @param x A number representing the relative size
#' @examples
#' df <- data.frame(x = 1:3, y = 1:3)
#' ggplot(df, aes(x, y)) +
#'   geom_point() +
#'   theme(axis.title.x = element_text(size = rel(2.5)))
#' @export
rel <- function(x) {
  structure(x, class = c("lwplot_rel", "rel"))
}

#' @export
print.lwplot_rel <- function(x, ...) print(noquote(paste(x, " *", sep = "")))

#' Reports whether x is a rel object
#' @param x An object to test
is.rel <- function(x) inherits(x, "rel")

# Given a theme object and element name, return a grob for the element
element_render <- function(theme, element, ..., name = NULL) {

  # Get the element from the theme, calculating inheritance
  el <- calc_element(element, theme)
  if (is.null(el)) {
    message("Theme element ", element, " missing")
    return(zeroGrob())
  }

  ggname(paste(element, name, sep = "."), element_grob(el, ...))
}


# Returns NULL if x is length 0
len0_null <- function(x) {
  if (length(x) == 0)  NULL
  else                 x
}

theme_linewidth <- function(element, size = NULL, linewidth = NULL) {
  linewidth %||% size %||% element$linewidth %||% element$size
}


#' Generate grid grob from theme element
#'
#' When both packages are loaded, lwplot and ggplot2 element objects can be
#' passed to either package's \code{element_grob()} function. Prefixed adapters
#' convert between the representations without replacing foreign methods.
#'
#' @param element Theme element, i.e. \code{element_rect} or similar.
#' @param ... Other arguments to control specific of rendering. This is
#'   usually at least position. See the source code for individual methods.
#' @keywords internal
#' @export
lwplot_element_grob <- function(element, ...) {
  UseMethod("lwplot_element_grob")
}

element_grob <- lwplot_element_grob

#' @export
lwplot_element_grob.lwplot_element_blank <- function(element, ...)  zeroGrob()

#' @export
lwplot_element_grob.lwplot_element_rect <- function(element, x = 0.5, y = 0.5,
  width = 1, height = 1,
  fill = NULL, colour = NULL, size = NULL, linetype = NULL, linewidth = NULL, ...) {

  # The gp settings can override element_gp
  line_width <- theme_linewidth(element, size, linewidth)
  gp <- gpar(lwd = len0_null(line_width * .pt), col = colour,
    fill = fill, lty = linetype)
  element_gp <- gpar(lwd = len0_null(theme_linewidth(element) * .pt),
    col = element$colour, fill = element$fill, lty = element$linetype)

  rectGrob(x, y, width, height, gp = utils::modifyList(element_gp, gp), ...)
}


#' @export
lwplot_element_grob.lwplot_element_text <- function(element, label = "", x = NULL, y = NULL,
  family = NULL, face = NULL, colour = NULL, size = NULL,
  hjust = NULL, vjust = NULL, angle = NULL, lineheight = NULL,
  margin = NULL, expand_x = FALSE, expand_y = FALSE, ...) {

  if (is.null(label))
    return(zeroGrob())

  vj <- vjust %||% element$vjust
  hj <- hjust %||% element$hjust
  margin <- margin %||% element$margin

  angle <- angle %||% element$angle
  if (is.null(angle)) {
    stop("Text element requires non-NULL value for 'angle'.")
  }

  # The gp settings can override element_gp
  gp <- gpar(fontsize = size, col = colour,
    fontfamily = family, fontface = face,
    lineheight = lineheight)
  element_gp <- gpar(fontsize = element$size, col = element$colour,
    fontfamily = element$family, fontface = element$face,
    lineheight = element$lineheight)

  titleGrob(label, x, y, hjust = hj, vjust = vj, angle = angle,
    gp = utils::modifyList(element_gp, gp), margin = margin,
    expand_x = expand_x, expand_y = expand_y, debug = element$debug)
}



#' @export
lwplot_element_grob.lwplot_element_line <- function(element, x = 0:1, y = 0:1,
  colour = NULL, size = NULL, linetype = NULL, lineend = NULL,
  default.units = "npc", id.lengths = NULL, linewidth = NULL, ...) {

  # The gp settings can override element_gp
  width <- theme_linewidth(element, size, linewidth)
  gp <- gpar(lwd = len0_null(width * .pt), col = colour,
    lty = linetype, lineend = lineend)
  element_gp <- gpar(lwd = len0_null(theme_linewidth(element) * .pt),
    col = element$colour, lty = element$linetype, lineend = element$lineend)

  polylineGrob(
    x, y, default.units = default.units,
    gp = utils::modifyList(element_gp, gp),
    id.lengths = id.lengths, ...
  )
}


lwplot_element_grob.default <- function(element, ...) {
  element <- normalize_element(element)
  if (!inherits(element, "lwplot_element")) {
    stop("Unknown theme element class: ", paste(class(element), collapse = "/"),
         call. = FALSE)
  }
  lwplot_element_grob(element, ...)
}

lwplot_element_grob_foreign <- function(element, ...) {
  converted <- as_ggplot2_element(element)
  element_grob_fun <- ggplot2_helper("element_grob")
  if (is.null(converted) || is.null(element_grob_fun)) {
    stop("Cannot convert this theme element for ggplot2", call. = FALSE)
  }
  element_grob_fun(converted, ...)
}


# Define an element's class and what other elements it inherits from
#
# @param class The name of class (like "element_line", "element_text",
#  or the reserved "character", which means a character vector (not
#  "character" class)
# @param inherit A vector of strings, naming the elements that this
#  element inherits from.
el_def <- function(class = NULL, inherit = NULL, description = NULL) {
  list(class = class, inherit = inherit, description = description)
}


# This data structure represents the theme elements and the inheritance
# among them.
.element_tree <- list(
  line                = el_def("element_line"),
  rect                = el_def("element_rect"),
  text                = el_def("element_text"),
  title               = el_def("element_text", "text"),
  axis.line           = el_def("element_line", "line"),
  axis.text           = el_def("element_text", "text"),
  axis.title          = el_def("element_text", "title"),
  axis.ticks          = el_def("element_line", "line"),
  legend.key.size     = el_def("unit"),
  panel.grid          = el_def("element_line", "line"),
  panel.grid.major    = el_def("element_line", "panel.grid"),
  panel.grid.minor    = el_def("element_line", "panel.grid"),
  strip.text          = el_def("element_text", "text"),

  axis.line.x         = el_def("element_line", "axis.line"),
  axis.line.x.top     = el_def("element_line", "axis.line.x"),
  axis.line.x.bottom  = el_def("element_line", "axis.line.x"),
  axis.line.y         = el_def("element_line", "axis.line"),
  axis.line.y.left    = el_def("element_line", "axis.line.y"),
  axis.line.y.right   = el_def("element_line", "axis.line.y"),
  axis.text.x         = el_def("element_text", "axis.text"),
  axis.text.x.top     = el_def("element_text", "axis.text.x"),
  axis.text.x.bottom  = el_def("element_text", "axis.text.x"),
  axis.text.y         = el_def("element_text", "axis.text"),
  axis.text.y.left    = el_def("element_text", "axis.text.y"),
  axis.text.y.right   = el_def("element_text", "axis.text.y"),
  axis.ticks.length   = el_def("unit"),
  axis.ticks.length.x = el_def("unit", "axis.ticks.length"),
  axis.ticks.length.x.top = el_def("unit", "axis.ticks.length.x"),
  axis.ticks.length.x.bottom = el_def("unit", "axis.ticks.length.x"),
  axis.ticks.length.y = el_def("unit", "axis.ticks.length"),
  axis.ticks.length.y.left = el_def("unit", "axis.ticks.length.y"),
  axis.ticks.length.y.right = el_def("unit", "axis.ticks.length.y"),
  axis.ticks.x        = el_def("element_line", "axis.ticks"),
  axis.ticks.x.top    = el_def("element_line", "axis.ticks.x"),
  axis.ticks.x.bottom = el_def("element_line", "axis.ticks.x"),
  axis.ticks.y        = el_def("element_line", "axis.ticks"),
  axis.ticks.y.left   = el_def("element_line", "axis.ticks.y"),
  axis.ticks.y.right  = el_def("element_line", "axis.ticks.y"),
  axis.title.x        = el_def("element_text", "axis.title"),
  axis.title.x.top    = el_def("element_text", "axis.title.x"),
  axis.title.x.bottom = el_def("element_text", "axis.title.x"),
  axis.title.y        = el_def("element_text", "axis.title"),
  axis.title.y.left   = el_def("element_text", "axis.title.y"),
  axis.title.y.right  = el_def("element_text", "axis.title.y"),

  legend.background   = el_def("element_rect", "rect"),
  legend.margin       = el_def("unit"),
  legend.key          = el_def("element_rect", "rect"),
  legend.key.height   = el_def("unit", "legend.key.size"),
  legend.key.width    = el_def("unit", "legend.key.size"),
  legend.text         = el_def("element_text", "text"),
  legend.text.align   = el_def("character"),
  legend.title        = el_def("element_text", "title"),
  legend.title.align  = el_def("character"),
  legend.position     = el_def("character"),  # Need to also accept numbers
  legend.direction    = el_def("character"),
  legend.justification = el_def("character"),
  legend.box          = el_def("character"),
  legend.box.just     = el_def("character"),

  panel.background    = el_def("element_rect", "rect"),
  panel.border        = el_def("element_rect", "rect"),
  panel.margin        = el_def("unit"),
  panel.margin.x      = el_def("unit", "panel.margin"),
  panel.margin.y      = el_def("unit", "panel.margin"),
  panel.spacing       = el_def("unit"),
  panel.spacing.x     = el_def("unit", "panel.spacing"),
  panel.spacing.y     = el_def("unit", "panel.spacing"),
  panel.grid.major.x  = el_def("element_line", "panel.grid.major"),
  panel.grid.major.y  = el_def("element_line", "panel.grid.major"),
  panel.grid.minor.x  = el_def("element_line", "panel.grid.minor"),
  panel.grid.minor.y  = el_def("element_line", "panel.grid.minor"),
  panel.ontop         = el_def("logical"),

  strip.background    = el_def("element_rect", "rect"),
  strip.text.x        = el_def("element_text", "strip.text"),
  strip.text.y        = el_def("element_text", "strip.text"),
  strip.switch.pad.grid = el_def("unit"),
  strip.switch.pad.wrap = el_def("unit"),

  plot.background     = el_def("element_rect", "rect"),
  plot.title          = el_def("element_text", "title"),
  plot.subtitle       = el_def("element_text", "text"),
  plot.caption        = el_def("element_text", "text"),
  plot.margin         = el_def("margin"),

  aspect.ratio        = el_def("character")
)


# Check that an element object has the proper class
#
# Given an element object and the name of the element, this function
# checks it against the element inheritance tree to make sure the
# element is of the correct class
#
# It throws error if invalid, and returns invisible() if valid.
#
# @param el an element
# @param elname the name of the element
validate_element <- function(el, elname) {
  eldef <- .element_tree[[elname]]

  if (is.null(eldef)) {
    stop('"', elname, '" is not a valid theme element name.')
  }

  # NULL values for elements are OK
  if (is.null(el)) return()

  if (eldef$class == "character") {
    # Need to be a bit looser here since sometimes it's a string like "top"
    # but sometimes its a vector like c(0,0)
    if (!is.character(el) && !is.numeric(el))
      stop("Element ", elname, " must be a string or numeric vector.")
  } else if (eldef$class == "margin") {
    if (!is.unit(el) && length(el) == 4)
      stop("Element ", elname, " must be a unit vector of length 4.")
  } else if (!inherits(el, eldef$class) && !inherits(el, "element_blank")) {
      stop("Element ", elname, " must be a ", eldef$class, " object.")
  }
  invisible()
}

theme_alias_map <- c(
  panel.spacing = "panel.margin",
  panel.spacing.x = "panel.margin.x",
  panel.spacing.y = "panel.margin.y",
  spacing = "panel.margin",
  margins = "plot.margin"
)

normalize_theme_elements <- function(elements) {
  for (from in names(theme_alias_map)) {
    if (!from %in% names(elements)) next
    to <- unname(theme_alias_map[[from]])
    if (!to %in% names(elements) || is.null(elements[[to]])) {
      elements[to] <- elements[from]
    }
    elements[from] <- NULL
  }
  elements
}

normalize_unit <- function(x) {
  if (!grid::is.unit(x)) return(x)
  if (!inherits(x, "S7_object") && !inherits(x, "ggplot2::margin")) return(x)
  is_margin <- inherits(x, "margin") || inherits(x, "ggplot2::margin")
  classes <- setdiff(class(x), c("S7_object", "ggplot2::margin"))
  if (is_margin) classes <- unique(c("margin", classes))
  class(x) <- classes
  attr(x, "_S7_version") <- NULL
  attr(x, "_S7_class") <- NULL
  x
}

is_foreign_element <- function(x) {
  inherits(x, "S7_object") || inherits(x, "ggplot2::element")
}

normalize_element <- function(x) {
  if (is.null(x)) return(NULL)
  if (grid::is.unit(x)) return(normalize_unit(x))
  if (!inherits(x, "element") || inherits(x, "lwplot_element")) return(x)
  if (inherits(x, "element_blank")) return(element_blank())
  if (!inherits(x, "element_line") && !inherits(x, "element_rect") &&
      !inherits(x, "element_text")) {
    return(NULL)
  }

  props <- as.list(x)
  inherit_blank <- attr(x, "inherit.blank", exact = TRUE) %||% props$inherit.blank
  if (inherits(x, "element_line")) {
    out <- element_line(
      colour = props$colour, size = props$size, linewidth = props$linewidth,
      linetype = props$linetype, lineend = props$lineend
    )
  } else if (inherits(x, "element_rect")) {
    out <- element_rect(
      fill = props$fill, colour = props$colour, size = props$size,
      linewidth = props$linewidth, linetype = props$linetype
    )
  } else {
    out <- element_text(
      family = props$family, face = props$face, colour = props$colour,
      size = props$size, hjust = props$hjust, vjust = props$vjust,
      angle = props$angle, lineheight = props$lineheight,
      margin = normalize_unit(props$margin), debug = props$debug
    )
  }
  extra <- setdiff(names(props), c(names(out), "inherit.blank", "class",
    "_S7_version", "_S7_class"))
  for (nm in extra) {
    if (!is.null(props[[nm]])) out[nm] <- props[nm]
  }
  if (!is.null(inherit_blank)) attr(out, "inherit.blank") <- inherit_blank
  out
}

is_foreign_theme <- function(x) {
  if (!is.theme(x) || !is.list(x) || inherits(x, "lwplot_theme")) return(FALSE)
  TRUE
}

ggplot2_helper <- function(name) {
  if (!isNamespaceLoaded("ggplot2")) return(NULL)
  if (!name %in% getNamespaceExports("ggplot2")) return(NULL)
  getExportedValue("ggplot2", name)
}

normalize_theme <- function(x) {
  if (!is_foreign_theme(x)) return(x)
  complete <- isTRUE(attr(x, "complete"))
  validate <- attr(x, "validate")
  if (is.null(validate)) validate <- TRUE
  complete_fun <- ggplot2_helper("complete_theme")
  calc_fun <- ggplot2_helper("calc_element")
  completed <- NULL
  if (!is.null(complete_fun) && !is.null(calc_fun)) {
    completed <- tryCatch(complete_fun(x), error = function(e) NULL)
  }
  resolved <- x
  items <- list()

  for (nm in names(resolved)) {
    target <- if (nm %in% names(theme_alias_map)) {
      unname(theme_alias_map[[nm]])
    } else {
      nm
    }
    value <- resolved[[nm]]
    if (!target %in% names(.element_tree)) {
      if (!isTRUE(validate)) {
        normalized <- normalize_element(value)
        if (is.null(value) || !is.null(normalized)) items[nm] <- list(normalized)
      }
      next
    }
    if (is.rel(value) && !inherits(value, "element")) {
      if (!is.null(completed)) {
        value <- tryCatch(calc_fun(nm, completed), error = function(e) value)
      }
    }
    normalized <- normalize_element(value)
    if (is.null(value) || !is.null(normalized)) items[nm] <- list(normalized)
  }

  items <- normalize_theme_elements(items)
  do.call(theme, c(items, list(complete = complete, validate = isTRUE(validate))))
}

as_ggplot2_unit <- function(x, margin = FALSE) {
  if (!grid::is.unit(x)) return(x)
  if (!margin) return(normalize_unit(x))
  margin_fun <- ggplot2_helper("margin")
  if (is.null(margin_fun)) return(normalize_unit(x))
  values <- unname(as.list(x))
  unit <- grid::unitType(x)[1]
  if (length(values) == 1) values <- rep(values, 4)
  if (length(values) != 4 || is.null(unit)) return(normalize_unit(x))
  do.call(margin_fun, list(
    t = values[[1]], r = values[[2]], b = values[[3]], l = values[[4]],
    unit = unit
  ))
}

as_ggplot2_element <- function(x) {
  if (is.null(x)) return(NULL)
  if (is_foreign_element(x)) x <- normalize_element(x)
  if (is.null(x)) return(NULL)
  if (grid::is.unit(x)) return(as_ggplot2_unit(x))
  if (inherits(x, "element_blank")) {
    constructor <- ggplot2_helper("element_blank")
    if (is.null(constructor)) return(NULL)
    return(constructor())
  }
  if (!inherits(x, "element")) return(x)

  props <- as.list(x)
  if (inherits(x, "element_line")) {
    constructor <- ggplot2_helper("element_line")
    args <- list(
      colour = props$colour, linewidth = props$linewidth,
      linetype = props$linetype, lineend = props$lineend,
      linejoin = props$linejoin, arrow = props$arrow,
      arrow.fill = props$arrow.fill
    )
    if (is.null(args$linewidth)) args$linewidth <- props$size
  } else if (inherits(x, "element_rect")) {
    constructor <- ggplot2_helper("element_rect")
    args <- list(
      fill = props$fill, colour = props$colour, linewidth = props$linewidth,
      linetype = props$linetype, linejoin = props$linejoin
    )
    if (is.null(args$linewidth)) args$linewidth <- props$size
  } else if (inherits(x, "element_text")) {
    constructor <- ggplot2_helper("element_text")
    args <- list(
      family = props$family, face = props$face, colour = props$colour,
      size = props$size, hjust = props$hjust, vjust = props$vjust,
      angle = props$angle, lineheight = props$lineheight,
      margin = as_ggplot2_unit(props$margin, margin = TRUE), debug = props$debug
    )
  } else {
    return(NULL)
  }
  if (is.null(constructor)) return(NULL)
  args$inherit.blank <- element_inherit_blank(x)
  args <- args[!vapply(args, is.null, logical(1))]
  do.call(constructor, args)
}

as_lwplot_theme <- function(x) {
  if (!is.theme(x)) {
    stop("`x` must be a theme object", call. = FALSE)
  }
  normalize_theme(x)
}

as_ggplot2_theme <- function(x) {
  if (!is.theme(x)) return(x)
  theme_fun <- ggplot2_helper("theme")
  if (is.null(theme_fun)) return(NULL)
  x <- normalize_theme(x)
  aliases <- c(
    panel.margin = "panel.spacing",
    panel.margin.x = "panel.spacing.x",
    panel.margin.y = "panel.spacing.y"
  )
  items <- list()
  for (nm in names(x)) {
    target <- if (nm %in% names(aliases)) unname(aliases[[nm]]) else nm
    value <- x[[nm]]
    if (grid::is.unit(value) && nm %in% c("plot.margin", "legend.margin")) {
      value <- as_ggplot2_unit(value, margin = TRUE)
    } else {
      value <- as_ggplot2_element(value)
    }
    if (is.null(value) && !is.null(x[[nm]])) next
    items[target] <- list(value)
  }
  complete <- isTRUE(attr(x, "complete"))
  validate <- attr(x, "validate")
  if (is.null(validate)) validate <- TRUE
  do.call(theme_fun, c(items, list(complete = complete, validate = isTRUE(validate))))
}

element_inherit_blank <- function(x) {
  value <- attr(x, "inherit.blank", exact = TRUE)
  if (is.null(value) && is.list(x)) value <- x$inherit.blank
  value
}

theme_element_name <- function(theme, candidates) {
  for (name in candidates) {
    if (!is.null(theme[[name]])) return(name)
  }
  candidates[length(candidates)]
}

theme_unit_value <- function(theme, candidates) {
  for (name in candidates) {
    if (is.null(theme[[name]])) next
    value <- tryCatch(calc_element(name, theme), error = function(e) theme[[name]])
    if (!is.null(value)) return(normalize_unit(value))
  }
  unit(0, "pt")
}

panel_spacing <- function(theme, direction) {
  if (direction == "x") {
    candidates <- c("panel.margin.x", "panel.spacing.x", "panel.margin", "panel.spacing")
  } else {
    candidates <- c("panel.margin.y", "panel.spacing.y", "panel.margin", "panel.spacing")
  }
  theme_unit_value(theme, candidates)
}
