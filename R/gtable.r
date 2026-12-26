gtable <- function(widths = list(), heights = list(), respect = FALSE,
                   name = "layout", rownames = NULL, colnames = NULL,
                   vp = NULL) {
  if (!is.null(vp)) {
    vp <- viewport(name = name, x = vp$x, y = vp$y, width = vp$width,
                   height = vp$height, just = vp$justification,
                   gp = vp$gp, xscale = vp$xscale, yscale = vp$yscale,
                   angle = vp$angle, clip = vp$clip)
  }
  layout <- data.frame(t = numeric(), l = numeric(), b = numeric(),
                       r = numeric(), z = numeric(), clip = character(),
                       name = character(), stringsAsFactors = FALSE)
  grid::gTree(grobs = list(), layout = layout, widths = widths,
              heights = heights, respect = respect, name = name,
              rownames = rownames, colnames = colnames, vp = vp,
              cl = c("lwplot_gtable", "gtable"))
}

is.gtable <- function(x) inherits(x, "gtable")

neg_to_pos <- function(x, max) {
  ifelse(x >= 0, x, max + 1 + x)
}

insert_unit <- function(x, values, after = length(x)) {
  lengx <- length(x)
  if (lengx == 0) return(values)
  if (length(values) == 0) return(x)
  if (after <= 0) {
    unit.c(values, x)
  } else if (after >= lengx) {
    unit.c(x, values)
  } else {
    unit.c(x[1L:after], values, x[(after + 1L):lengx])
  }
}

new_data_frame <- function(x) {
  as.data.frame(x, stringsAsFactors = FALSE, check.names = FALSE)
}

z_normalise <- function(x, i = 1) {
  layout <- x$layout
  layout$z <- rank(layout$z, ties.method = "first") + i - 1
  x$layout <- new_data_frame(layout)
  x
}

z_arrange_gtables <- function(gtables, z) {
  if (length(gtables) != length(z)) {
    stop("'gtables' and 'z' must be the same length")
  }
  zmax <- 0
  for (i in order(z)) {
    if (nrow(gtables[[i]]$layout) > 0) {
      gtables[[i]] <- z_normalise(gtables[[i]], zmax + 1)
      zmax <- max(gtables[[i]]$layout$z)
    }
  }
  gtables
}

gtable_add_grob <- function(x, grobs, t, l, b = t, r = l, z = Inf,
                           clip = "on", name = x$name) {
  if (is.grob(grobs)) grobs <- list(grobs)
  if (!is.list(grobs) || any(!vapply(grobs, is.grob, logical(1)))) {
    stop("'grobs' must be a single grob or a list of grobs")
  }
  n_grobs <- length(grobs)
  if (is.logical(clip)) clip <- ifelse(clip, "on", "off")
  layout <- x$layout
  z <- rep(z, length.out = n_grobs)
  zval <- c(layout$z, z[!is.infinite(z)])
  if (length(zval) == 0) {
    zmin <- 1
    zmax <- 0
  } else {
    zmin <- min(zval)
    zmax <- max(zval)
  }
  z[z == -Inf] <- zmin - rev(seq_len(sum(z == -Inf)))
  z[z == Inf] <- zmax + seq_len(sum(z == Inf))
  x_row <- length(x$heights)
  x_col <- length(x$widths)
  t <- rep(neg_to_pos(t, x_row), length.out = n_grobs)
  b <- rep(neg_to_pos(b, x_row), length.out = n_grobs)
  l <- rep(neg_to_pos(l, x_col), length.out = n_grobs)
  r <- rep(neg_to_pos(r, x_col), length.out = n_grobs)
  clip <- rep(clip, length.out = n_grobs)
  name <- rep(name, length.out = n_grobs)
  x$grobs <- c(x$grobs, grobs)
  x$layout <- new_data_frame(list(
    t = c(layout$t, t),
    l = c(layout$l, l),
    b = c(layout$b, b),
    r = c(layout$r, r),
    z = c(layout$z, z),
    clip = c(layout$clip, clip),
    name = c(layout$name, name)))
  x
}

gtable_add_cols <- function(x, widths, pos = -1) {
  n <- length(widths)
  pos <- neg_to_pos(pos, length(x$widths))
  x$widths <- insert_unit(x$widths, widths, pos)
  layout <- x$layout
  layout$l <- ifelse(layout$l > pos, layout$l + n, layout$l)
  layout$r <- ifelse(layout$r > pos, layout$r + n, layout$r)
  x$layout <- new_data_frame(layout)
  x
}

gtable_add_rows <- function(x, heights, pos = -1) {
  n <- length(heights)
  pos <- neg_to_pos(pos, length(x$heights))
  x$heights <- insert_unit(x$heights, heights, pos)
  layout <- x$layout
  layout$t <- ifelse(layout$t > pos, layout$t + n, layout$t)
  layout$b <- ifelse(layout$b > pos, layout$b + n, layout$b)
  x$layout <- new_data_frame(layout)
  x
}

gtable_add_col_space <- function(x, width) {
  n <- length(x$widths) - 1
  if (n == 0) return(x)
  if (!(length(width) == 1 || length(width) == n)) {
    stop("'width' must be of length 1 or ncol - 1")
  }
  width <- rep(width, length.out = n)
  for (i in rev(seq_len(n))) {
    x <- gtable_add_cols(x, width[i], pos = i)
  }
  x
}

gtable_add_row_space <- function(x, height) {
  n <- length(x$heights) - 1
  if (n == 0) return(x)
  if (!(length(height) == 1 || length(height) == n)) {
    stop("'height' must be of length 1 or nrow - 1")
  }
  height <- rep(height, length.out = n)
  for (i in rev(seq_len(n))) {
    x <- gtable_add_rows(x, height[i], pos = i)
  }
  x
}

gtable_width <- function(x) sum(x$widths)

gtable_height <- function(x) sum(x$heights)

gtable_row <- function(name, grobs, height = NULL, widths = NULL,
                      z = NULL, vp = NULL, clip = "inherit") {
  if (is.null(height)) {
    height <- unit(max(unlist(lapply(grobs, height_cm))), "cm")
  }
  if (is.null(widths)) {
    widths <- rep(unit(1, "null"), length(grobs))
  }
  if (is.null(z)) z <- Inf
  table <- gtable(widths = widths, heights = height, name = name,
                  vp = vp, colnames = names(grobs))
  table <- gtable_add_grob(table, grobs, l = seq_along(grobs),
                           t = 1, z = z, clip = clip)
  table
}

gtable_col <- function(name, grobs, width = NULL, heights = NULL,
                      z = NULL, vp = NULL, clip = "inherit") {
  if (is.null(width)) {
    width <- unit(max(unlist(lapply(grobs, width_cm))), "cm")
  }
  if (is.null(heights)) {
    heights <- rep(unit(1, "null"), length(grobs))
  }
  if (is.null(z)) z <- Inf
  table <- gtable(widths = width, heights = heights, name = name,
                  vp = vp, rownames = names(grobs))
  table <- gtable_add_grob(table, grobs, t = seq_along(grobs),
                           l = 1, z = z, clip = clip)
  table
}

gtable_matrix <- function(name, grobs, widths = NULL, heights = NULL,
                         z = NULL, respect = FALSE, clip = "on", vp = NULL) {
  if (length(widths) != ncol(grobs)) {
    stop("'widths' must be the same as the number of columns in 'grobs'")
  }
  if (length(heights) != nrow(grobs)) {
    stop("'heights' must be the same as the number of rows in 'grobs'")
  }
  if (!is.null(z) && !identical(dim(grobs), dim(z))) {
    stop("'z' must be either NULL or have the same dimensions as 'grobs'")
  }
  if (is.null(z)) z <- Inf
  table <- gtable(widths = widths, heights = heights, name = name,
                  respect = respect, vp = vp, rownames = rownames(grobs),
                  colnames = colnames(grobs))
  table <- gtable_add_grob(table, grobs, t = c(row(grobs)),
                           l = c(col(grobs)), z = as.vector(z), clip = clip)
  table
}

gtable_row_spacer <- function(widths) {
  gtable_add_cols(gtable(), widths)
}

gtable_col_spacer <- function(heights) {
  gtable_add_rows(gtable(), heights)
}

compare_unit_rows <- function(x, y, comp) {
  if (length(y) == 0) return(x)
  if (length(x) == 0) return(y)
  if (is.list(x) || is.list(y)) {
    if (identical(comp, pmin)) return(unit.pmin(x, y))
    if (identical(comp, pmax)) return(unit.pmax(x, y))
    stop("comparison not supported")
  }
  x_attr <- attributes(x)
  x_val <- unclass(x)
  y_val <- unclass(y)
  if (!identical(x_attr$unit, attributes(y)$unit)) {
    stop("comparison of units with different types not supported")
  }
  x_unit <- x_attr$unit
  `attributes<-`(comp(x_val, y_val), x_attr)
}

cbind_gtable <- function(x, y, size = "max") {
  if (length(x$heights) != length(y$heights)) {
    stop("'x' and 'y' must have the same number of rows")
  }
  x_col <- length(x$widths)
  y_col <- length(y$widths)
  if (x_col == 0) return(y)
  if (y_col == 0) return(x)
  lay_x <- x$layout
  lay_y <- y$layout
  x$layout <- new_data_frame(list(
    t = c(lay_x$t, lay_y$t),
    l = c(lay_x$l, lay_y$l + x_col),
    b = c(lay_x$b, lay_y$b),
    r = c(lay_x$r, lay_y$r + x_col),
    z = c(lay_x$z, lay_y$z),
    clip = c(lay_x$clip, lay_y$clip),
    name = c(lay_x$name, lay_y$name)))
  x$widths <- insert_unit(x$widths, y$widths)
  x$colnames <- c(x$colnames, y$colnames)
  size <- match.arg(size, c("first", "last", "max", "min"))
  x$heights <- switch(size,
                      first = x$heights,
                      last = y$heights,
                      min = compare_unit_rows(x$heights, y$heights, pmin),
                      max = compare_unit_rows(x$heights, y$heights, pmax))
  x$grobs <- append(x$grobs, y$grobs)
  x
}

rbind_gtable <- function(x, y, size = "max") {
  if (length(x$widths) != length(y$widths)) {
    stop("'x' and 'y' must have the same number of columns")
  }
  x_row <- length(x$heights)
  y_row <- length(x$heights)
  if (x_row == 0) return(y)
  if (y_row == 0) return(x)
  lay_x <- x$layout
  lay_y <- y$layout
  x$layout <- new_data_frame(list(
    t = c(lay_x$t, lay_y$t + x_row),
    l = c(lay_x$l, lay_y$l),
    b = c(lay_x$b, lay_y$b + x_row),
    r = c(lay_x$r, lay_y$r),
    z = c(lay_x$z, lay_y$z),
    clip = c(lay_x$clip, lay_y$clip),
    name = c(lay_x$name, lay_y$name)))
  x$heights <- insert_unit(x$heights, y$heights)
  x$rownames <- c(x$rownames, y$rownames)
  size <- match.arg(size, c("first", "last", "max", "min"))
  x$widths <- switch(size,
                     first = x$widths,
                     last = y$widths,
                     min = compare_unit_rows(x$widths, y$widths, pmin),
                     max = compare_unit_rows(x$widths, y$widths, pmax))
  x$grobs <- append(x$grobs, y$grobs)
  x
}

cbind.lwplot_gtable <- function(..., size = "max", z = NULL) {
  gtables <- list(...)
  if (!is.null(z)) {
    gtables <- z_arrange_gtables(gtables, z)
  }
  Reduce(function(x, y) cbind_gtable(x, y, size = size), gtables)
}

rbind.lwplot_gtable <- function(..., size = "max", z = NULL) {
  gtables <- list(...)
  if (!is.null(z)) {
    gtables <- z_arrange_gtables(gtables, z)
  }
  Reduce(function(x, y) rbind_gtable(x, y, size = size), gtables)
}

dim.lwplot_gtable <- function(x) c(length(x$heights), length(x$widths))

vpname <- function(row) {
  row <- unclass(row)
  paste0(row$name, ".", row$t, "-", row$r, "-", row$b, "-", row$l)
}

child_vp <- function(vp_name, t, r, b, l, clip) {
  viewport(name = vp_name, layout.pos.row = t:b, layout.pos.col = l:r,
          clip = clip)
}

gtable_layout <- function(x) {
  grid::grid.layout(nrow = length(x$heights), heights = x$heights,
                    ncol = length(x$widths), widths = x$widths,
                    respect = x$respect)
}

makeContext.lwplot_gtable <- function(x) {
  layoutvp <- viewport(layout = gtable_layout(x), name = x$name)
  if (is.null(x$vp)) {
    x$vp <- layoutvp
  } else {
    x$vp <- grid::vpStack(x$vp, layoutvp)
  }
  x
}

makeContent.lwplot_gtable <- function(x) {
  child_name <- vpname(x$layout)
  children_vps <- mapply(child_vp, vp_name = child_name,
                        t = x$layout$t, r = x$layout$r,
                        b = x$layout$b, l = x$layout$l,
                        clip = x$layout$clip, SIMPLIFY = FALSE)
  x$grobs <- mapply(grid::grobTree, x$grobs, name = child_name,
                    vp = children_vps, SIMPLIFY = FALSE)
  ord <- order(x$layout$z)
  setChildren(x, do.call(grid::gList, x$grobs[ord]))
}

widthDetails.lwplot_gtable <- function(x) grid::absolute.size(gtable_width(x))

heightDetails.lwplot_gtable <- function(x) grid::absolute.size(gtable_height(x))

dimnames.lwplot_gtable <- function(x, ...) list(x$rownames, x$colnames)

`dimnames<-.lwplot_gtable` <- function(x, value) {
  x$rownames <- value[[1]]
  x$colnames <- value[[2]]
  if (anyDuplicated(x$rownames)) {
    stop("rownames must be distinct")
  }
  if (anyDuplicated(x$colnames)) {
    stop("colnames must be distinct")
  }
  x
}
`[.lwplot_gtable` <- function(x, i, j) {
  rows <- stats::setNames(seq_along(x$heights), rownames(x))[i]
  cols <- stats::setNames(seq_along(x$widths), colnames(x))[j]
  rows_cur <- stats::na.omit(rows)
  cols_cur <- stats::na.omit(cols)
  if ((length(rows) > 1 && any(diff(rows_cur) < 1)) ||
      (length(cols) > 1 && any(diff(cols_cur) < 1))) {
    stop("'i' and 'j' must be increasing sequences of numbers")
  }
  i_pos <- seq_along(x$heights) %in% rows_cur
  j_pos <- seq_along(x$widths) %in% cols_cur
  x$heights <- x$heights[rows_cur]
  x$rownames <- x$rownames[rows_cur]
  x$widths <- x$widths[cols_cur]
  x$colnames <- x$colnames[cols_cur]
  layout <- x$layout
  keep <- layout$t %in% rows_cur & layout$b %in% rows_cur &
    layout$l %in% cols_cur & layout$r %in% cols_cur
  x$grobs <- x$grobs[keep]
  adj_rows <- cumsum(!stats::na.omit(i_pos))
  adj_cols <- cumsum(!stats::na.omit(j_pos))
  layout$r <- layout$r - adj_cols[layout$r]
  layout$l <- layout$l - adj_cols[layout$l]
  layout$t <- layout$t - adj_rows[layout$t]
  layout$b <- layout$b - adj_rows[layout$b]
  x$layout <- new_data_frame(layout)[keep, ]
  if (anyNA(rows)) {
    for (i in which(is.na(rows))) {
      x <- gtable_add_rows(x, unit(0, "mm"), i - 1)
    }
  }
  if (anyNA(cols)) {
    for (i in which(is.na(cols))) {
      x <- gtable_add_cols(x, unit(0, "mm"), i - 1)
    }
  }
  x
}


length.lwplot_gtable <- function(x) length(x$grobs)

print.lwplot_gtable <- function(x, zsort = FALSE, ...) {
  cat("TableGrob (", length(x$heights), " x ", length(x$widths),
      ") \"", x$name, "\": ", length(x$grobs), " grobs\n", sep = "")
  if (nrow(x$layout) == 0) return(invisible(x))
  pos <- as.data.frame(format(as.matrix(x$layout[c("t", "r", "b", "l")])),
                       stringsAsFactors = FALSE)
  grobNames <- vapply(x$grobs, as.character, character(1))
  info <- data.frame(
    z = x$layout$z,
    cells = paste("(", pos$t, "-", pos$b, ",", pos$l, "-", pos$r, ")", sep = ""),
    name = x$layout$name,
    grob = grobNames
  )
  if (zsort) info <- info[order(x$layout$z), ]
  print(info)
  invisible(x)
}

t.lwplot_gtable <- function(x) {
  new <- x
  layout <- unclass(x$layout)
  old_lay <- layout
  layout$t <- old_lay$l
  layout$r <- old_lay$b
  layout$b <- old_lay$r
  layout$l <- old_lay$t
  new$layout <- new_data_frame(layout)
  new$widths <- x$heights
  new$heights <- x$widths
  new
}

plot.lwplot_gtable <- function(x, bg = NULL, grill = NULL, ...) {
  grid.newpage()
  if (!is.null(bg)) grid.rect(gp = gpar(fill = bg))
  if (!is.null(grill)) {
    grid <- seq(0, 1, length.out = 20)
    grid.grill(h = grid, v = grid, gp = gpar(col = grill))
  }
  grid.draw(x)
}

as.gtable.lwplot_gtable <- function(x, ...) x
