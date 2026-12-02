## from reshape2

#' Figure out margining variables.
#'
#' Given the variables that form the rows and columns, and a set of desired
#' margins, works out which ones are possible. Variables that can't be
#' margined over are dropped silently.
#'
#' @param vars a list of character vectors giving the variables in each
#'   dimension
#' @param margins a character vector of variable names to compute margins for.
#'   \code{TRUE} will compute all possible margins.
#' @keywords manip internal
#' @return list of margining combinations, or \code{NULL} if none. These are
#'   the combinations of variables that should have their values set to
#'   \code{(all)}
margins <- function(vars, margins = NULL) {
    if (is.null(margins) || identical(margins, FALSE)) return(NULL)

    all_vars <- unlist(vars)
    if (isTRUE(margins)) {
        margins <- all_vars
    }

    ## Start by grouping margins by dimension
    dims <- lapply(vars, intersect, margins)

    ## Next, ensure high-level margins include lower-levels
    dims <- mapply(function(vars, margin) {
        lapply(margin, downto, vars)
    }, vars, dims, SIMPLIFY = FALSE, USE.NAMES = FALSE)

    ## Finally, find intersections across all dimensions
    seq_0 <- function(x) c(0, seq_along(x))
    indices <- expand.grid(lapply(dims, seq_0), KEEP.OUT.ATTRS = FALSE)
    ## indices <- indices[rowSums(indices) > 0, ]

    lapply(seq_len(nrow(indices)), function(i){
        unlist(mapply("[", dims, indices[i, ], SIMPLIFY = FALSE))
    })
}

upto <- function(a, b) {
    b[seq_len(match(a, b, nomatch = 0))]
}
downto <- function(a, b) {
    rev(upto(a, rev(b)))
}

#' Add margins to a data frame.
#'
#' Rownames are silently stripped. All margining variables will be converted
#' to factors.
#'
#' @param df input data frame
#' @param vars a list of character vectors giving the variables in each
#'   dimension
#' @param margins a character vector of variable names to compute margins for.
#'   \code{TRUE} will compute all possible margins.
#' @export
add_margins <- function(df, vars, margins = TRUE) {
    margin_vars <- margins(vars, margins)

    ## Return data frame if no margining necessary
    if (length(margin_vars) == 0) return(df)

    ## Prepare data frame for addition of margins
    addAll <- function(x) {
        x <- addNA(x, TRUE)
        factor(x, levels = c(levels(x), "(all)"), exclude = NULL)
    }
    vars <- unique(unlist(margin_vars))
    df[vars] <- lapply(df[vars], addAll)

    rownames(df) <- NULL

    ## Loop through all combinations of margin variables, setting
    ## those variables to (all)
    #margin_dfs <- llply(margin_vars, function(vars) {
    margin_dfs <- lapply(margin_vars, function(vars) {  # DEdd changed to base R
        df[vars] <- rep(list(factor("(all)")), length(vars))
        df
    })

    ##rbind.fill(margin_dfs)
    do.call(rbind, margin_dfs)
}

#' Melt a data frame
#'
#' @param df a data.frame
#' @param id.vars id variables
#' @param measure.vars measured variables
#' @param variable.name name for the variable column
#' @param value.name name for the value column
#' @param ... remaining arguments
#' @param na.rm remove missing values
#' @param variable.factor return the variable column as a factor
#' @param value.factor return the value column as a factor
#' @return A melted data.frame
#' @export
dtmelt <- function(df, id.vars = NULL, measure.vars = NULL,
                   variable.name = "variable", value.name = "value",
                   ..., na.rm = FALSE, variable.factor = TRUE,
                   value.factor = FALSE) {
    if (!is.data.frame(df)) df <- as.data.frame(df)
    nms <- names(df)

    resolve <- function(x) {
        if (is.null(x)) return(NULL)
        if (is.numeric(x)) return(nms[as.integer(x)])
        as.character(x)
    }

    measure_list <- is.list(measure.vars)
    if (measure_list) {
        measure.vars <- lapply(measure.vars, resolve)
    } else {
        measure.vars <- resolve(measure.vars)
    }
    id.vars <- resolve(id.vars)

    if (is.null(id.vars) && is.null(measure.vars)) {
        numeric_col <- vapply(df, function(x) {
            is.numeric(x) || is.integer(x) || is.logical(x)
        }, logical(1))
        id.vars <- nms[!numeric_col]
        measure.vars <- nms[numeric_col]
    } else if (is.null(measure.vars)) {
        measure.vars <- setdiff(nms, id.vars)
    } else if (is.null(id.vars)) {
        used <- if (measure_list) unlist(measure.vars) else measure.vars
        id.vars <- setdiff(nms, used)
    }

    melt_piece <- function(value_cols, variable, value_names) {
        piece <- df[id.vars]
        piece[[variable.name]] <- variable
        for (i in seq_along(value_cols)) {
            value <- df[[value_cols[i]]]
            if (!isTRUE(value.factor) && is.factor(value)) {
                value <- as.character(value)
            }
            piece[[value_names[i]]] <- value
        }
        piece
    }

    if (measure_list) {
        lengths <- vapply(measure.vars, length, integer(1))
        if (length(unique(lengths)) > 1L) {
            stop("measure.vars must have the same length", call. = FALSE)
        }
        n_measure <- if (length(lengths) == 0L) 0L else lengths[1]
        if (missing(value.name)) {
            value.name <- if (length(measure.vars) > 1L) {
                paste0("value", seq_along(measure.vars))
            } else {
                "value"
            }
        }
        if (length(value.name) != length(measure.vars)) {
            stop("value.name must match measure.vars", call. = FALSE)
        }
        pieces <- lapply(seq_len(n_measure), function(i) {
            variable <- if (isTRUE(variable.factor)) {
                factor(i, levels = seq_len(n_measure))
            } else {
                i
            }
            value_cols <- vapply(measure.vars, `[`, character(1), i)
            melt_piece(value_cols, variable, value.name)
        })
        out <- do.call(rbind, pieces)
        value_names <- value.name
    } else {
        pieces <- lapply(measure.vars, function(col) {
            variable <- if (isTRUE(variable.factor)) {
                factor(col, levels = measure.vars)
            } else {
                col
            }
            melt_piece(col, variable, value.name[1])
        })
        out <- do.call(rbind, pieces)
        value_names <- value.name[1]
    }

    if (isTRUE(na.rm)) {
        out <- out[stats::complete.cases(out[value_names]), , drop = FALSE]
    }
    rownames(out) <- NULL
    out
}

#' Replacement for reshape on outer
#'
#' @param N dimension
#' @return A data.frame corresponding to `melt` on `outer(1:N,1:N)`
#' @export
dtouter <- function(N) {
    df <- data.frame(X1=rep(1:N,N), X2=rep(1:N, each=N))
    df$value <- df$X1 * df$X1
    df
}

