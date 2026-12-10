#' Fortify method for objects from the sf package.
#'
#' This function turns an \code{sf} object or \code{sfc} geometry column into
#' a data frame that can more easily be plotted with lwplot. Each geometry is
#' converted into one or more rows with \code{long} and \code{lat} columns
#' holding the coordinates, together with \code{order}, \code{id},
#' \code{piece}, \code{group} and \code{hole} columns that identify the
#' pieces of each geometry. For polygons, the \code{hole} flag marks the
#' inner rings; points and lines never have holes.
#'
#' If \code{region} is given, all geometries sharing the same region value
#' are unioned together into a single region. To figure out the correct
#' variable name for region, inspect \code{as.data.frame(model)}.
#'
#' @param model \code{sf} or \code{sfc} object to convert into a data frame.
#' @param data not used by this method
#' @param region name of variable used to split up regions
#' @param ... not used by this method
#' @name fortify.sf
#' @seealso \code{\link{geom_polygon}}
#' @examples
#' if (requireNamespace("sf", quietly = TRUE)) {
#'   square <- function(x, y) {
#'     sf::st_polygon(list(matrix(c(x, x + 1, x + 1, x, x,
#'       y, y, y + 1, y + 1, y), ncol = 2)))
#'   }
#'   geoms <- sf::st_sfc(square(0, 0), square(2, 0), crs = 4326)
#'   head(fortify(geoms))
#'
#'   regions <- sf::st_sf(data.frame(region = c("one", "two")),
#'     geometry = geoms)
#'   head(fortify(regions, region = "region"))
#'
#'   ggplot(regions) +
#'     geom_polygon(aes(x = long, y = lat, group = group)) +
#'     coord_quickmap()
#' }
NULL

#' @rdname ggplot
#' @export
#' @method ggplot sf
ggplot.sf <- function(data, mapping = aes(), ..., environment = parent.frame()) {
  ggplot.data.frame(fortify(data, ...), mapping, environment = environment)
}

#' @rdname fortify.sf
#' @export
#' @method fortify sf
fortify.sf <- function(model, data, region = NULL, ...) {
  geoms <- sf::st_geometry(model)

  if (is.null(region)) {
    return(fortify(geoms, ...))
  }

  if (!region %in% names(model)) {
    stop("Column '", region, "' not found in data", call. = FALSE)
  }

  regs <- model[[region]]
  vals <- unique(stats::na.omit(regs))
  out <- do.call(rbind, lapply(vals, function(r) {
    idx <- !is.na(regs) & regs == r
    u <- sf::st_union(geoms[idx])
    df <- fortify(u)
    df$id <- r
    df$group <- interaction(df$id, df$piece, drop = TRUE)
    df
  }))

  if (is.null(out)) {
    return(sfc_empty())
  }

  out$order <- seq_len(nrow(out))
  unrowname(out)
}

#' @rdname fortify.sf
#' @export
#' @method fortify sfc
fortify.sfc <- function(model, data, ...) {
  if (length(model) == 0) {
    return(sfc_empty())
  }

  pieces <- lapply(seq_along(model), function(i) {
    parts <- sfc_parts(model[[i]])
    lapply(seq_along(parts), function(j) {
      m <- parts[[j]]$part
      data.frame(long = m[, 1], lat = m[, 2], id = i, piece = j,
        hole = parts[[j]]$hole)
    })
  })

  out <- do.call(rbind, unlist(pieces, recursive = FALSE))
  if (is.null(out)) {
    return(sfc_empty())
  }

  out$order <- seq_len(nrow(out))
  out$group <- interaction(out$id, out$piece, drop = TRUE)
  out[, c("long", "lat", "order", "id", "piece", "group", "hole")]
}

sfc_parts <- function(g) {
  type <- as.character(sf::st_geometry_type(g))
  switch(type,
    "POINT" = ,
    "LINESTRING" = {
      coords <- sf::st_coordinates(g)
      list(list(part = coords[, c("X", "Y"), drop = FALSE], hole = FALSE))
    },
    "MULTIPOINT" = {
      lapply(seq_along(g), function(j) {
        list(part = matrix(g[[j]][1:2], ncol = 2L), hole = FALSE)
      })
    },
    "MULTILINESTRING" = {
      lapply(seq_along(g), function(j) {
        list(part = g[[j]], hole = FALSE)
      })
    },
    "POLYGON" = {
      lapply(seq_along(g), function(j) {
        list(part = g[[j]], hole = j > 1L)
      })
    },
    "MULTIPOLYGON" = {
      out <- list()
      for (k in seq_along(g)) {
        rings <- g[[k]]
        for (j in seq_along(rings)) {
          out[[length(out) + 1L]] <- list(part = rings[[j]], hole = j > 1L)
        }
      }
      out
    },
    "GEOMETRYCOLLECTION" = {
      out <- list()
      for (k in seq_along(g)) {
        sub_parts <- sfc_parts(g[[k]])
        for (p in sub_parts) {
          out[[length(out) + 1L]] <- p
        }
      }
      out
    },
    {
      coords <- sf::st_coordinates(g)
      if (nrow(coords) == 0L) {
        list()
      } else {
        list(list(part = coords[, c("X", "Y"), drop = FALSE], hole = FALSE))
      }
    }
  )
}

sfc_empty <- function() {
  data.frame(long = numeric(), lat = numeric(), order = integer(),
    id = integer(), piece = integer(), group = factor(), hole = logical())
}