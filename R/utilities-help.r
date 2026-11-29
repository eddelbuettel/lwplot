aesthetics <- function(x) {
  req_aes <- x$required_aes
  def_aes <- names(x$default_aes)
  def_aes <- setdiff(def_aes, req_aes)
  if (length(req_aes) == 0) {
    # Suppress warnings which occur when sorting NULL
    return(suppressWarnings(sort(names(x$default_aes))))
  }
  if (length(def_aes) == 0) {
    return(sort(x$required_aes))
  }
  # Return a list with elements tagged as required or default
  result <- c(req_aes, def_aes)
  attr(result, "required") <- req_aes
  return(result)
}
geom_aesthetics <- function(x) {
  aesthetics(find_subclass("Geom", x))
}
stat_aesthetics <- function(x) {
  aesthetics(find_subclass("Stat", x))
}

rd_aesthetics <- function(type, name) {
  obj <- switch(type,
    geom = find_subclass("Geom", name),
    stat = find_subclass("Stat", name)
  )
  aes_list <- aesthetics(obj)
  req_aes <- attr(aes_list, "required")

  lines <- character()
  for (i in seq_along(aes_list)) {
    if (!is.null(req_aes) && any(req_aes == aes_list[i])) {
      lines <- c(lines, paste0("  \\strong{", aes_list[i], "}"))
    } else {
      lines <- c(lines, paste0("  \\code{", aes_list[i], "}"))
    }
  }

  paste("\\code{", type, "_", name, "} ",
    "understands the following aesthetics (required aesthetics are in bold):\n\n",
    "\\itemize{\n",
    paste(lines, collapse = "\n"),
    "\n}\n", sep = "")
}
