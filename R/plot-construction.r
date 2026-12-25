#' Add a new component to a ggplot or theme object.
#'
#' This operator allows you to add objects to a ggplot or theme object.
#'
#' If the first object is an object of class \code{ggplot}, you can add
#' the following types of objects, and it will return a modified ggplot
#' object.
#'
#' \itemize{
#'   \item \code{data.frame}: replace current data.frame
#'      (must use \code{\%+\%})
#'   \item \code{uneval}: replace current aesthetics
#'   \item \code{layer}: add new layer
#'   \item \code{theme}: update plot theme
#'   \item \code{scale}: replace current scale
#'   \item \code{coord}: override current coordinate system
#'   \item \code{facet}: override current coordinate faceting
#' }
#'
#' If the first object is an object of class \code{theme}, you can add
#' another theme object. This will return a modified theme object.
#'
#' For theme objects, the \code{+} operator and the \code{\%+replace\%}
#' can be used to modify elements in themes.
#'
#' The \code{+} operator updates the elements of e1 that differ from
#' elements specified (not NULL) in e2.
#' Thus this operator can be used to incrementally add or modify attributes
#' of a ggplot theme.
#'
#' In contrast, the \code{\%+replace\%} operator replaces the
#' entire element; any element of a theme not specified in e2 will not be
#' present in the resulting theme (i.e. NULL).
#' Thus this operator can be used to overwrite an entire theme.
#'
#' @examples
#' ### Adding objects to a ggplot object
#' p <- ggplot(mtcars, aes(wt, mpg, colour = disp)) +
#'   geom_point()
#'
#' p
#' p + coord_cartesian(ylim = c(0, 40))
#' p + scale_colour_continuous(breaks = c(100, 300))
#' p + guides(colour = "colourbar")
#'
#' # Use a different data frame
#' m <- mtcars[1:10, ]
#' p %+% m
#'
#' ### Adding objects to a theme object
#' # Compare these results of adding theme objects to other theme objects
#' add_el <- theme_grey() + theme(text = element_text(family = "Times"))
#' rep_el <- theme_grey() %+replace% theme(text = element_text(family = "Times"))
#'
#' add_el$text
#' rep_el$text
#'
#' @param e1 An object of class \code{ggplot} or \code{theme}
#' @param e2 A component to add to \code{e1}
#' @export
#' @seealso \code{\link{theme}}
#' @method + gg
#' @rdname gg-add
ggplot2_plus_method <- function() {
  if (!isNamespaceLoaded("ggplot2")) return(NULL)
  ns <- asNamespace("ggplot2")
  info <- getNamespaceInfo(ns, "S3methods")
  if (is.matrix(info) && ncol(info) >= 3) {
    hit <- which(info[, 1] == "+" & info[, 2] == "gg")
    if (length(hit) && is.function(info[hit[1], 3])) return(info[hit[1], 3])
  }
  method <- tryCatch(utils::getS3method("+", "gg", envir = ns), error = function(e) NULL)
  if (is.function(method) &&
      !identical(environmentName(environment(method)), "lwplot")) method
}

native_plot <- function(x) {
  inherits(x, "lwplot") ||
    (is.ggplot(x) && !inherits(x, "ggplot2::ggplot") && !inherits(x, "S7_object"))
}

native_theme <- function(x) is.theme(x) && !is_foreign_theme(x)

"+.lwplot" <- function(e1, e2) {
  .reload_s3()
  e2name <- deparse(substitute(e2))

  if (is.theme(e1) && is.theme(e2)) {
    if (native_theme(e1) || native_theme(e2)) {
      return(add_theme(normalize_theme(e1), normalize_theme(e2), e2name))
    }
  } else if (native_plot(e1) && is.theme(e2)) {
    return(add_ggplot(e1, normalize_theme(e2), e2name))
  } else if (is.ggplot(e1) && native_theme(e2)) {
    converted <- as_ggplot2_theme(e2)
    plus <- ggplot2_plus_method()
    if (!is.null(converted) && !is.null(plus)) return(plus(e1, converted))
    stop("Cannot add a native theme to this ggplot2 plot", call. = FALSE)
  } else if (native_theme(e1)) {
    return(add_theme(e1, e2, e2name))
  } else if (native_plot(e1)) {
    return(add_ggplot(e1, e2, e2name))
  }

  plus <- ggplot2_plus_method()
  if (!is.null(plus)) return(plus(e1, e2))
  stop("Don't know how to add ", e2name, " to this object", call. = FALSE)
}

"+.lwplot_theme" <- `+.lwplot`
"+.theme" <- `+.lwplot`
"+.ggplot" <- `+.lwplot`
"+.gg" <- `+.lwplot`


#' @rdname gg-add
#' @export
"%+%" <- `+.lwplot`


add_ggplot <- function(p, object, objectname) {
  if (is.null(object)) return(p)

  .reload_s3()
  if (is.theme(object)) object <- normalize_theme(object)
  p <- plot_clone(p)
  if (is.data.frame(object)) {
    p$data <- object
  } else if (is.theme(object)) {
    p$theme <- update_theme(p$theme, object)
  } else if (inherits(object, "Scale")) {
    p$scales$add(object)
  } else if (inherits(object, "labels")) {
    p <- update_labels(p, object)
  } else if (inherits(object, "guides")) {
    p <- update_guides(p, object)
  } else if (inherits(object, "uneval")) {
      p$mapping <- defaults(object, p$mapping)

      labels <- lapply(object, deparse)
      names(labels) <- names(object)
      p <- update_labels(p, labels)
  } else if (is.Coord(object)) {
      p$coordinates <- object
      p
  } else if (is.facet(object)) {
      p$facet <- object
      p
  } else if (is.list(object)) {
    for (o in object) {
      p <- p + o
    }
  } else if (is.layer(object)) {
    p$layers <- append(p$layers, object)

    # Add any new labels
    mapping <- make_labels(object$mapping)
    default <- make_labels(object$stat$default_aes)
    new_labels <- defaults(mapping, default)
    p$labels <- defaults(p$labels, new_labels)
  } else {
    stop("Don't know how to add ", objectname, " to a plot",
      call. = FALSE)
  }
  set_last_plot(p)
  p
}
