# Base R helpers used internally by lwplot

defaults <- function(x, y) c(x, y[setdiff(names(y), names(x))])

unrowname <- function(x) {
  rownames(x) <- NULL
  x
}

revalue <- function(x, replace) {
  if (is.null(replace)) return(x)
  idx <- match(x, names(replace))
  out <- x
  out[!is.na(idx)] <- unname(replace[idx[!is.na(idx)]])
  out
}

rename <- function(x, replace, warn_missing = TRUE) {
  nms <- names(x)
  if (is.null(nms)) return(x)
  newnms <- revalue(nms, replace)
  if (warn_missing && any(is.na(match(nms, names(replace))))) {
    warning("The following `from` values were not present in `x`: ",
      paste(nms[is.na(match(nms, names(replace)))], collapse = ", "),
      call. = FALSE)
  }
  names(x) <- newnms
  x
}

quickdf <- function(lst) {
  rows <- unique(vapply(lst, NROW, integer(1)))
  stopifnot(length(rows) <= 1L)
  n <- if (length(rows) == 0L) 0L else rows
  nm <- names(lst)
  if (is.null(nm)) nm <- rep("", length(lst))
  blank <- nm == ""
  nm[blank] <- paste0("X", seq_len(sum(blank)))
  names(lst) <- nm
  class(lst) <- "data.frame"
  attr(lst, "row.names") <- c(NA_integer_, -n)
  lst
}

id_var <- function(x, drop = FALSE) {
  if (length(x) == 0) return(structure(integer(), n = 0L))
  if (!is.null(attr(x, "n")) && !drop) return(x)
  if (is.factor(x) && !drop) {
    x <- addNA(x, ifany = TRUE)
    id <- as.integer(x)
    n <- length(levels(x))
  } else {
    lev <- sort(unique(x), na.last = TRUE)
    id <- match(x, lev)
    n <- max(id)
  }
  structure(id, n = n)
}

id <- function(vars, drop = FALSE) {
  lengths <- vapply(vars, length, integer(1))
  vars <- vars[lengths != 0]
  if (length(vars) == 0) {
    n <- nrow(vars)
    if (is.null(n)) n <- 0L
    return(structure(seq_len(n), n = n))
  }
  if (length(vars) == 1) return(id_var(vars[[1]], drop = drop))
  ids <- rev(lapply(vars, id_var, drop = drop))
  p <- length(ids)
  ndistinct <- vapply(ids, attr, numeric(1), "n", USE.NAMES = FALSE)
  n <- prod(ndistinct)
  if (n > 2^31) {
    char_id <- do.call(paste, c(ids, sep = "\r"))
    res <- match(char_id, unique(char_id))
  } else {
    combs <- c(1, cumprod(ndistinct[-p]))
    mat <- do.call(cbind, ids)
    res <- c((mat - 1L) %*% combs + 1L)
  }
  attr(res, "n") <- n
  if (drop) id_var(res, drop = TRUE) else structure(as.integer(res), n = n)
}

split_indices <- function(group, n = 0L) {
  unname(split(seq_along(group), factor(group, levels = seq_len(n))))
}

rbind_fill <- function(...) {
  dfs <- list(...)
  if (length(dfs) == 1 && is.list(dfs[[1]]) && !is.data.frame(dfs[[1]])) {
    dfs <- dfs[[1]]
  }
  dfs <- Filter(Negate(is.null), dfs)
  if (length(dfs) == 0) return(NULL)
  if (length(dfs) == 1) return(unrowname(dfs[[1]]))
  allnms <- unique(unlist(lapply(dfs, names)))
  dfs <- lapply(dfs, function(df) {
    for (nm in setdiff(allnms, names(df))) df[[nm]] <- NA
    df[allnms]
  })
  unrowname(do.call(rbind, dfs))
}

ddply <- function(.data, .variables, .fun = NULL, ..., .drop = TRUE) {
  if (nrow(.data) == 0) return(.data)
  vars <- as_quoted(.variables)
  if (length(vars) == 0) return(unrowname(.fun(.data, ...)))
  splits <- eval_quoted(vars, .data)
  ids <- id(splits, drop = .drop)
  idx <- split_indices(as.integer(ids), attr(ids, "n"))
  res <- lapply(idx, function(i) .fun(.data[i, , drop = FALSE], ...))
  keep <- !vapply(res, is.null, logical(1))
  if (!any(keep)) return(data.frame())
  res <- res[keep]
  idx <- idx[keep]
  rows <- vapply(res, NROW, integer(1))
  labels <- do.call(rbind, lapply(idx, function(i) {
    .data[i[1], names(splits), drop = FALSE]
  }))
  labels <- labels[rep(seq_len(nrow(labels)), rows), , drop = FALSE]
  rownames(labels) <- NULL
  resdf <- rbind_fill(res)
  cbind(labels[setdiff(names(labels), names(resdf))], resdf)
}

dlply <- function(.data, .variables, .fun = NULL, ..., .drop = TRUE) {
  vars <- as_quoted(.variables)
  splits <- eval_quoted(vars, .data)
  ids <- id(splits, drop = .drop)
  idx <- split_indices(as.integer(ids), attr(ids, "n"))
  lapply(idx, function(i) .fun(.data[i, , drop = FALSE], ...))
}

ldply <- function(.data, .fun = NULL, ...) {
  x <- as.list(.data)
  res <- if (is.null(.fun)) x else lapply(x, .fun, ...)
  nms <- names(x)
  ids <- NULL
  if (!is.null(nms)) {
    keep <- !vapply(res, is.null, logical(1))
    res <- res[keep]
    nms <- nms[keep]
    rows <- vapply(res, NROW, integer(1))
    ids <- rep(nms, rows)
  }
  out <- rbind_fill(res)
  if (!is.null(out) && !is.null(ids) && !".id" %in% names(out)) {
    out <- cbind(data.frame(.id = ids, stringsAsFactors = FALSE), out)
  }
  unrowname(out)
}

llply <- function(.data, .fun = NULL, ...) {
  if (is.null(.fun)) return(as.list(.data))
  lapply(.data, .fun, ...)
}

laply <- function(.data, .fun = NULL, ...) {
  if (is.null(.fun)) return(unlist(.data))
  unlist(lapply(.data, .fun, ...), use.names = FALSE)
}

alply <- function(.data, .margins, .fun = NULL, ...) {
  lapply(seq_len(nrow(.data)), function(i) .fun(.data[i, , drop = FALSE], ...))
}

mlply <- function(.data, .fun = NULL, ...) {
  do.call(Map, c(list(.fun), as.list(.data)))
}

count <- function(df, vars = NULL, wt_var = NULL) {
  if (is.null(wt_var)) {
    ddply(df, vars, function(d) data.frame(freq = nrow(d)))
  } else {
    ddply(df, vars, function(d) data.frame(freq = sum(d[[wt_var]])))
  }
}

summarise <- function(.data, ...) {
  out <- eval(substitute(list(...)), .data, parent.frame())
  data.frame(out, stringsAsFactors = FALSE)
}

arrange <- function(df, ...) {
  ord <- eval(substitute(order(...)), df, parent.frame())
  unrowname(df[ord, , drop = FALSE])
}

join_keys <- function(x, y, by) {
  key <- function(df) do.call(paste, c(lapply(df[by], as.character), sep = "\r"))
  keys <- c(key(x), key(y))
  ids <- match(keys, unique(keys))
  n_x <- nrow(x)
  list(
    x = ids[seq_len(n_x)],
    y = ids[n_x + seq_len(nrow(y))],
    n = length(unique(keys))
  )
}

round_any <- function(x, accuracy, f = round) {
  f(x / accuracy) * accuracy
}

tryapply <- function(lst, fun, ...) {
  Filter(Negate(is.null), lapply(lst, function(x) {
    tryCatch(fun(x, ...), error = function(e) NULL)
  }))
}

as_quoted <- function(x, env = parent.frame()) {
  if (is.null(x)) return(structure(list(), env = env, class = c("lwplot_quoted", "quoted")))
  if (inherits(x, "quoted")) return(x)
  if (is.character(x) || is.factor(x)) {
    exprs <- lapply(as.character(x), function(z) parse(text = z)[[1]])
  } else if (is.name(x)) {
    exprs <- list(x)
  } else if (inherits(x, "formula")) {
    exprs <- as_quoted_formula(x)
  } else if (is.call(x)) {
    exprs <- as.list(x)[-1]
  } else {
    exprs <- list(x)
  }
  structure(exprs, env = env, class = c("lwplot_quoted", "quoted"))
}

as_quoted_formula <- function(x) {
  simplify <- function(f) {
    if (length(f) == 2 && f[[1]] == as.name("~")) return(simplify(f[[2]]))
    if (length(f) < 3) return(list(f))
    op <- f[[1]]
    a <- f[[2]]
    b <- f[[3]]
    if (op == as.name("+") || op == as.name("*") || op == as.name("~")) {
      c(simplify(a), simplify(b))
    } else {
      list(f)
    }
  }
  simplify(x)
}

names.lwplot_quoted <- function(x) {
  if (length(unclass(x)) == 0L) return(NULL)
  part_names <- vapply(unclass(x), function(z) paste(deparse(z), collapse = ""), character(1))
  user_names <- names(unclass(x))
  if (!is.null(user_names)) part_names[user_names != ""] <- user_names[user_names != ""]
  unname(part_names)
}

c.lwplot_quoted <- function(...) {
  args <- list(...)
  out <- do.call(c, lapply(args, unclass))
  attr(out, "env") <- attr(args[[1]], "env")
  class(out) <- c("lwplot_quoted", "quoted")
  out
}

`[.lwplot_quoted` <- function(x, i, ...) {
  if (missing(i)) i <- TRUE
  env <- attr(x, "env")
  out <- unclass(x)[i]
  attr(out, "env") <- env
  class(out) <- c("lwplot_quoted", "quoted")
  out
}

eval_quoted <- function(exprs, envir = NULL, enclos = NULL, try = FALSE) {
  if (is.numeric(exprs)) return(envir[exprs])
  qenv <- if (inherits(exprs, "quoted")) attr(exprs, "env") else parent.frame()
  if (is.null(envir)) envir <- qenv
  if (is.data.frame(envir) && is.null(enclos)) enclos <- qenv
  results <- if (try) {
    lapply(exprs, function(e) {
      tryCatch(eval(e, envir = envir, enclos = enclos), error = function(e) NULL)
    })
  } else {
    lapply(exprs, eval, envir = envir, enclos = enclos)
  }
  names(results) <- names(exprs)
  results
}
