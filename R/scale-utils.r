# Utility functions for scales (base R only).
#
# These replace the small helper functions that lwplot previously
# obtained from the scales package. They are intentionally simple:
# correctness for the standard use cases of this package, not the
# full API of the scales package.

# Numeric helpers ----------------------------------------------------------

zero_range <- function(x, tol = 1000 * .Machine$double.eps) {
  if (length(x) == 1) return(TRUE)
  if (length(x) != 2) stop("`x` must be length 1 or 2.")
  if (anyNA(x)) return(NA)
  if (x[1] == x[2]) return(TRUE)
  if (any(is.infinite(x))) return(FALSE)
  x <- as.numeric(unclass(x))
  m <- min(abs(x))
  if (m == 0) return(FALSE)
  abs((x[1] - x[2]) / m) < tol
}

expand_range <- function(range, mul = 0, add = 0, zero_width = 1) {
  if (is.null(range)) return()
  width <- if (zero_range(range)) zero_width else diff(range)
  range + c(-1, 1) * (width * mul + add)
}

discard <- function(x, range = c(0, 1)) {
  x[x >= range[1] & x <= range[2]]
}

censor <- function(x, range = c(0, 1), only.finite = TRUE) {
  finite <- if (only.finite) is.finite(x) else TRUE
  x[finite & x < range[1]] <- NA_real_
  x[finite & x > range[2]] <- NA_real_
  x
}

squish <- function(x, range = c(0, 1), only.finite = TRUE) {
  finite <- if (only.finite) is.finite(x) else TRUE
  x[finite & x < range[1]] <- range[1]
  x[finite & x > range[2]] <- range[2]
  x
}

squish_infinite <- function(x, range = c(0, 1)) {
  x[x == -Inf] <- range[1]
  x[x == Inf] <- range[2]
  x
}

rescale <- function(x, to = c(0, 1), from = NULL) {
  if (is.null(x)) return(NULL)
  if (inherits(x, "Date") || inherits(x, "POSIXt")) {
    x <- as.numeric(x)
    if (!is.null(from)) from <- as.numeric(from)
  }
  if (is.null(from)) from <- range(x, na.rm = TRUE)
  if (zero_range(from) || zero_range(to)) {
    return(ifelse(is.na(x), NA, mean(to)))
  }
  (x - from[1]) / diff(from) * diff(to) + to[1]
}

round_any <- function(x, accuracy, f = round) {
  f(x / accuracy) * accuracy
}

pretty_breaks <- function(n = 5, ...) {
  n_default <- n
  force(n_default)
  function(x, n = n_default) {
    if (length(x) > 0 && zero_range(range(as.numeric(x), na.rm = TRUE))) {
      return(x[1])
    }
    breaks <- pretty(x, n, ...)
    names(breaks) <- attr(breaks, "labels")
    breaks
  }
}

fullseq <- function(range, size, ...) {
  range <- sort(range)
  if (inherits(range, "Date") || inherits(range, "POSIXt")) {
    return(seq(range[1], range[2], by = size))
  }
  if (zero_range(range)) {
    return(range + size * c(-1, 1) / 2)
  }
  seq(round_any(range[1], size, floor), round_any(range[2], size, ceiling),
    by = size)
}

# Range training -----------------------------------------------------------

train_continuous <- function(new, existing = NULL) {
  if (is.null(new)) return(existing)
  if (is.factor(new) || !typeof(new) %in% c("integer", "double")) {
    stop("Discrete value supplied to a continuous scale.")
  }
  new <- as.numeric(new)
  existing <- if (is.null(existing)) numeric() else as.numeric(existing)
  vals <- c(new[is.finite(new)], existing[is.finite(existing)])
  if (length(vals) == 0) return(existing)
  range(vals)
}

#' @keywords internal
clevels <- function(x, drop = FALSE) {
  if (is.null(x)) return(character())
  if (!is.null(levels(x))) {
    if (drop) x <- droplevels(x)
    values <- levels(x)
    if (any(is.na(x))) values <- c(values, NA)
    values
  } else {
    sort(unique(x))
  }
}

train_discrete <- function(new, existing = NULL, drop = FALSE) {
  if (is.null(new)) return(existing)
  if (!is.discrete(new)) {
    stop("Continuous value supplied to a discrete scale.")
  }
  new_is_factor <- is.factor(new)
  old_is_factor <- is.factor(existing)
  new <- clevels(new, drop = drop)
  if (is.null(existing)) return(new)

  if (old_is_factor && !is.factor(existing)) {
    existing <- factor(existing, existing)
  }
  if (!is.character(existing)) {
    existing <- clevels(existing)
  } else {
    existing <- sort(existing)
  }

  if (new_is_factor && !old_is_factor) {
    tmp <- existing
    existing <- new
    new <- tmp
    tmp <- old_is_factor
    old_is_factor <- new_is_factor
    new_is_factor <- tmp
  }

  new_levels <- setdiff(new, existing)
  if (length(new_levels) == 0) return(existing)

  range <- c(existing, new_levels)
  if (old_is_factor) return(range)
  sort(range)
}

# Palettes -----------------------------------------------------------------

#' @keywords internal
identity_pal <- function() {
  function(x) x
}

rescale_pal <- function(range = c(0.1, 1)) {
  function(x) rescale(x, range, c(0, 1))
}

rescale_max <- function(x, to = c(0, 1), from = NULL) {
  if (is.null(from)) from <- range(x, na.rm = TRUE)
  x / from[2] * to[2]
}

rescale_mid <- function(x, to, from, mid = 0, ...) {
  if (zero_range(from) || zero_range(to)) {
    return(ifelse(is.na(x), NA, mean(to)))
  }
  extent <- 2 * max(abs(from - mid))
  (x - mid) / extent * diff(to) + mean(to)
}

area_pal <- function(range = c(1, 6)) {
  function(x) rescale(sqrt(x), range, c(0, 1))
}

abs_area <- function(max) {
  force(max)
  function(x) rescale(sqrt(abs(x)), c(0, max), c(0, 1))
}

#' @keywords internal
#' @param start Luminance of the low end of the grey ramp
#' @param end Luminance of the high end of the grey ramp
grey_pal <- function(start = 0.2, end = 0.8) {
  function(n) grDevices::grey.colors(n, start = start, end = end)
}

#' @keywords internal
#' @param h Range of hues to use in the palette, e.g. \code{c(0, 360)}.
#' @param c Chroma at which to plot the hues
#' @param l Luminance at which to plot the hues
#' @param h.start Shifts the hue range by this amount
#' @param direction Degrees of colour to use. Can be either 1 (forward) or -1 (reverse).
hue_pal <- function(h = c(0, 360) + 15, c = 100, l = 65, h.start = 0, direction = 1) {
  if (length(h) != 2) stop("`h` must have length 2.")
  if (length(l) != 1) stop("`l` must have length 1.")
  if (length(c) != 1) stop("`c` must have length 1.")
  function(n) {
    if (n == 0) stop("Must request at least one colour from a hue palette.")
    h <- h
    if ((diff(h) %% 360) < 1) h[2] <- h[2] - 360 / n
    hues <- seq(h[1], h[2], length.out = n)
    hues <- (hues + h.start) %% 360
    pal <- grDevices::hcl(hues, c, l)
    if (direction == -1) rev(pal) else pal
  }
}

shape_pal <- function(solid = TRUE) {
  force(solid)
  function(n) {
    if (n > 6) {
      warning("The shape palette can deal with a maximum of 6 discrete values because more than 6 becomes difficult to discriminate")
    }
    if (solid) {
      c(16, 17, 15, 3, 7, 8)[seq_len(n)]
    } else {
      c(1, 2, 0, 3, 7, 8)[seq_len(n)]
    }
  }
}

linetype_pal <- function() {
  types <- c("solid", "22", "42", "44", "13", "1343", "73",
    "2262", "12223242", "F282", "F4448444", "224282F2", "F1")
  function(n) {
    if (n > length(types)) {
      stop("The linetype palette can only provide ", length(types),
        " distinct linetypes.")
    }
    types[seq_len(n)]
  }
}

# Colour ramps -------------------------------------------------------------

colour_ramp <- function(colours, na.color = NA) {
  if (length(colours) == 0) {
    stop("Must provide at least one colour to create a colour ramp")
  }
  if (length(colours) == 1) {
    return(function(x) ifelse(is.na(x), na.color, colours))
  }
  colours <- tolower(colours)
  lab_in <- t(vapply(seq_along(colours), function(i) {
    rgb <- grDevices::col2rgb(colours[i]) / 255
    grDevices::convertColor(matrix(as.vector(rgb), nrow = 1),
      from = "sRGB", to = "Lab")
  }, numeric(3)))
  x_in <- seq(0, 1, length.out = length(colours))
  l_interp <- stats::approxfun(x_in, lab_in[, 1])
  u_interp <- stats::approxfun(x_in, lab_in[, 2])
  v_interp <- stats::approxfun(x_in, lab_in[, 3])
  function(x) {
    if (length(x) == 0) return(character())
    lab <- cbind(l_interp(x), u_interp(x), v_interp(x))
    srgb <- grDevices::convertColor(lab, from = "Lab", to = "sRGB")
    out <- rep(NA_character_, nrow(srgb))
    ok <- which(!is.na(srgb[, 1]))
    for (i in ok) {
      out[i] <- grDevices::rgb(srgb[i, 1], srgb[i, 2], srgb[i, 3])
    }
    out[is.na(out)] <- na.color
    out
  }
}

#' @keywords internal
#' @param colours Vector of colours to use for the gradient
#' @param values Positions for the colours in the range [0, 1]. If \code{NULL}, the colours are evenly spaced.
#' @param space Interpolation space. Only \code{"Lab"} is supported.
gradient_n_pal <- function(colours, values = NULL, space = "Lab") {
  if (!identical(space, "Lab")) {
    stop("`space = ", space, "` is not supported. Only 'Lab' is available.")
  }
  ramp <- colour_ramp(colours)
  force(values)
  function(x) {
    if (length(x) == 0) return(character())
    if (!is.null(values)) {
      xs <- seq(0, 1, length.out = length(values))
      f <- stats::approxfun(values, xs)
      x <- f(x)
    }
    ramp(x)
  }
}

#' @keywords internal
#' @param low Colour for the low end of the gradient
#' @param high Colour for the high end of the gradient
#' @param space Interpolation space. Only \code{"Lab"} is supported.
seq_gradient_pal <- function(low = "#2B6788", high = "#90503F", space = "Lab") {
  gradient_n_pal(c(low, high), space = space)
}

#' @keywords internal
#' @param low Colour for the low end of the gradient
#' @param mid Colour for the middle of the gradient
#' @param high Colour for the high end of the gradient
#' @param space Interpolation space. Only \code{"Lab"} is supported.
div_gradient_pal <- function(low = "#2B6788", mid = "#CBCBCB",
                             high = "#90503F", space = "Lab") {
  gradient_n_pal(c(low, mid, high), space = space)
}

muted <- function(colour, l = 30, c = 70) {
  colour <- as.character(colour)
  rgb <- grDevices::col2rgb(colour) / 255
  luv <- grDevices::convertColor(t(rgb), from = "sRGB", to = "Luv")
  h <- (atan2(luv[, "v"], luv[, "u"]) * 180 / pi + 360) %% 360
  grDevices::hcl(h, c, l)
}

# Transforms ---------------------------------------------------------------

format_format <- function(...) {
  function(x) {
    if (!is.null(names(x))) return(names(x))
    ret <- format(x, ..., trim = TRUE, justify = "left")
    ret[is.na(x)] <- NA
    ret
  }
}

extended_breaks <- function(n = 5, ...) {
  n_default <- n
  force(n_default)
  function(x, n = n_default) {
    if (length(x) == 0) return(numeric())
    pretty(x, n, ...)
  }
}

regular_minor_breaks <- function(reverse = FALSE) {
  function(b, limits, n) {
    b <- b[!is.na(b)]
    if (length(b) < 2) return()
    bd <- diff(b)[1]
    if (!reverse) {
      if (min(limits) < min(b)) b <- c(b[1] - bd, b)
      if (max(limits) > max(b)) b <- c(b, b[length(b)] + bd)
    } else {
      if (max(limits) > max(b)) b <- c(b[1] - bd, b)
      if (min(limits) < min(b)) b <- c(b, b[length(b)] + bd)
    }
    seq_between <- function(a, b) {
      seq(a, b, length.out = n + 1)[-(n + 1)]
    }
    breaks <- unlist(Map(seq_between, b[-length(b)], b[-1]))
    c(breaks, b[length(b)])
  }
}

new_transform <- function(name, transform, inverse, d_transform = NULL,
                           d_inverse = NULL, breaks = extended_breaks(),
                           minor_breaks = regular_minor_breaks(),
                           format = format_format(),
                           domain = c(-Inf, Inf)) {
  if (is.character(transform)) transform <- match.fun(transform)
  if (is.character(inverse)) inverse <- match.fun(inverse)
  structure(list(name = name, transform = transform, inverse = inverse,
    d_transform = d_transform, d_inverse = d_inverse,
    breaks = breaks, minor_breaks = minor_breaks, format = format,
    domain = domain), class = "transform")
}

identity_trans <- function() {
  new_transform("identity", "force", "force",
    d_transform = function(x) rep(1, length(x)),
    d_inverse = function(x) rep(1, length(x)))
}

breaks_log <- function(base = 10, n = 5) {
  n_default <- n
  force(n_default)
  function(x, n = n_default) {
    raw_rng <- suppressWarnings(range(x, na.rm = TRUE))
    if (any(!is.finite(raw_rng))) return(numeric())
    rng <- log(raw_rng, base = base)
    mn <- floor(rng[1])
    mx <- ceiling(rng[2])
    if (mx == mn) return(base^mn)
    by <- floor((mx - mn) / n) + 1
    breaks <- base^seq(mn, mx, by = by)
    relevant <- base^rng[1] <= breaks & breaks <= base^rng[2]
    if (sum(relevant) >= (n - 2)) return(breaks)
    while (by > 1) {
      by <- by - 1
      breaks <- base^seq(mn, mx, by = by)
      relevant <- base^rng[1] <= breaks & breaks <= base^rng[2]
      if (sum(relevant) >= (n - 2)) return(breaks)
    }
    base^seq(rng[1], rng[2], length.out = n)
  }
}

log10_trans <- function() {
  new_transform("log10", function(x) log10(x), function(x) 10^x,
    breaks = breaks_log(10))
}

log2_trans <- function() {
  new_transform("log2", function(x) log2(x), function(x) 2^x,
    breaks = breaks_log(2))
}

log1p_trans <- function() {
  new_transform("log1p", "log1p", "expm1",
    d_transform = function(x) 1 / (1 + x),
    d_inverse = "exp",
    domain = c(-1 + .Machine$double.eps, Inf))
}

reverse_trans <- function() {
  new_transform("reverse", function(x) -x, function(x) -x,
    d_transform = function(x) rep(-1, length(x)),
    d_inverse = function(x) rep(-1, length(x)),
    minor_breaks = regular_minor_breaks(reverse = TRUE))
}

sqrt_trans <- function() {
  new_transform("sqrt", "sqrt", function(x) ifelse(x < 0, NA_real_, x^2),
    d_transform = function(x) 0.5 / sqrt(x),
    d_inverse = function(x) 2 * x,
    domain = c(0, Inf))
}

exp_trans <- function(base = exp(1)) {
  new_transform(paste0("power-", format(base)), function(x) base^x,
    function(x) log(x, base = base),
    d_transform = function(x) base^x * log(base),
    d_inverse = function(x) 1 / x / log(base))
}

probit_trans <- function() {
  new_transform("probit", function(x) stats::qnorm(x), function(x) stats::pnorm(x),
    d_transform = function(x) 1 / stats::dnorm(stats::qnorm(x)),
    d_inverse = function(x) stats::dnorm(x),
    domain = c(0, 1))
}

date_trans <- function() {
  new_transform("date",
    function(x) {
      if (!inherits(x, "Date")) stop("`date` transform requires Date objects")
      structure(as.numeric(x), names = names(x))
    },
    function(x) structure(x, class = "Date"),
    breaks = pretty_breaks(),
    domain = as.numeric(c(-Inf, Inf)))
}

time_trans <- function() {
  new_transform("time",
    function(x) {
      if (!inherits(x, "POSIXt")) stop("`time` transform requires POSIXt objects")
      as.numeric(x)
    },
    function(x) structure(x, class = c("POSIXct", "POSIXt"), tzone = "UTC"),
    breaks = pretty_breaks(),
    domain = as.numeric(c(-Inf, Inf)))
}

is.transform <- function(x) inherits(x, "transform")

as_trans <- function(x) {
  if (is.transform(x)) return(x)
  if (!is.character(x) || length(x) != 1) {
    stop("`trans` must be a transform object or a single string.")
  }
  switch(x,
    identity = identity_trans(),
    log10 = log10_trans(),
    log2 = log2_trans(),
    log1p = log1p_trans(),
    reverse = reverse_trans(),
    sqrt = sqrt_trans(),
    exp = exp_trans(exp(1)),
    probit = probit_trans(),
    date = date_trans(),
    time = time_trans(),
    stop("Could not find a transform named `", x, "`.")
  )
}

# Date/time helpers ---------------------------------------------------------

date_breaks <- function(width = "1 month") {
  force(width)
  function(x) fullseq(x, width)
}

date_format <- function(format = "%Y-%m-%d", ...) {
  force(format)
  function(x) format(x, format)
}
