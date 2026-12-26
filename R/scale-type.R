foreign_scale_name <- function() {
  calls <- sys.calls()
  frames <- sys.frames()
  for (i in seq_along(calls)) {
    call <- calls[[i]]
    if (!is.call(call) || length(call) == 0L) next
    head <- call[[1L]]
    if (!is.symbol(head) ||
        !as.character(head) %in% c("find_scale", "add_missing")) next
    caller <- tryCatch(sys.function(i), error = function(e) NULL)
    if (!is.function(caller) ||
        !identical(environmentName(environment(caller)), "ggplot2")) next
    frame <- frames[[i]]
    if (exists("scale", envir = frame, inherits = FALSE)) {
      name <- get("scale", envir = frame, inherits = FALSE)
    } else if (exists("scale_name", envir = frame, inherits = FALSE)) {
      name <- get("scale_name", envir = frame, inherits = FALSE)
    } else {
      next
    }
    if (!is.character(name) || length(name) != 1L ||
        !name %in% getNamespaceExports("ggplot2")) next
    return(name)
  }
  NULL
}

foreign_guide_name <- function() {
  calls <- sys.calls()
  frames <- sys.frames()
  for (i in seq_along(calls)) {
    call <- calls[[i]]
    if (!is.call(call) || length(call) == 0L) next
    head <- call[[1L]]
    if (!is.symbol(head) || !identical(as.character(head), "validate_guide")) next
    caller <- tryCatch(sys.function(i), error = function(e) NULL)
    if (!is.function(caller) ||
        !identical(environmentName(environment(caller)), "ggplot2")) next
    frame <- frames[[i]]
    if (!exists("guide", envir = frame, inherits = FALSE)) next
    guide <- get("guide", envir = frame, inherits = FALSE)
    if (!is.character(guide) || length(guide) != 1L ||
        !guide %in% c("legend", "colourbar", "colorbar")) next
    name <- paste0("guide_", guide)
    if (name %in% getNamespaceExports("ggplot2")) return(name)
  }
  NULL
}

find_scale <- function(aes, x, env = parent.frame()) {
  type <- scale_type(x)
  candidates <- paste("scale", aes, type, sep = "_")

  for (scale in candidates) {
    scale_f <- find_global(scale, env, mode = "function")
    if (!is.null(scale_f))
      return(scale_f())
  }

  # Failure to find a scale is not an error because some "aesthetics" don't
  # need scales (e.g. group), and it allows others to extend ggplot2 with
  # their own aesthetics

  return(NULL)
}

# Look for object first in parent environment and if not found, then in
# ggplot2 namespace environment.  This makes it possible to override default
# scales by setting them in the parent environment.
find_global <- function(name, env, mode = "any") {
  nsenv <- asNamespace("lwplot")
  if (exists(name, envir = env, mode = mode)) {
    value <- get(name, envir = env, mode = mode)
    if (is.function(value) && identical(environmentName(environment(value)), "ggplot2") &&
        exists(name, envir = nsenv, mode = mode, inherits = FALSE)) {
      return(get(name, envir = nsenv, mode = mode))
    }
    return(value)
  }

  if (exists(name, envir = nsenv, mode = mode)) {
    return(get(name, envir = nsenv, mode = mode))
  }

  NULL
}

# Determine default type of a scale
lwplot_scale_type <- function(x) UseMethod("lwplot_scale_type")

scale_type <- lwplot_scale_type

#' @export
lwplot_scale_type.default <- function(x) {
  message("Don't know how to automatically pick scale for object of type ",
          paste(class(x), collapse = "/"), ". Defaulting to continuous.")
  "continuous"
}

#' @export
lwplot_scale_type.AsIs <- function(x) "identity"

#' @export
lwplot_scale_type.logical <- function(x) "discrete"

#' @export
lwplot_scale_type.character <- function(x) "discrete"

#' @export
lwplot_scale_type.ordered <- function(x) c("ordinal", "discrete")

#' @export
lwplot_scale_type.factor <- function(x) "discrete"

#' @export
lwplot_scale_type.POSIXt <- function(x) c("datetime", "continuous")

#' @export
lwplot_scale_type.Date <- function(x) c("date", "continuous")

#' @export
lwplot_scale_type.numeric <- function(x) "continuous"
