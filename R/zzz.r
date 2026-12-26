mixed_s7_guard <- function(e1, e2) {
  stop(
    "Cannot combine lwplot and ggplot2 objects with `+`. Use constructors from one package and convert themes explicitly with `as_lwplot_theme()` or `as_ggplot2_theme()`.",
    call. = FALSE
  )
}

.register_mixed_s7 <- function() {
  if (!isNamespaceLoaded("ggplot2") || !isNamespaceLoaded("S7")) {
    return(invisible(NULL))
  }
  s7 <- asNamespace("S7")
  if (!exists("base_ops", envir = s7, inherits = FALSE)) {
    return(invisible(NULL))
  }
  ops <- get("base_ops", envir = s7, inherits = FALSE)
  if (is.null(ops[["+"]])) return(invisible(NULL))
  new_s3_class <- getExportedValue("S7", "new_S3_class")
  get_method <- getExportedValue("S7", "method")
  register_method <- get("method<-", envir = s7, inherits = FALSE)
  native_classes <- c("lwplot", "lwplot_theme")
  foreign_classes <- c("ggplot2::ggplot", "ggplot2::theme")
  for (native_class in native_classes) {
    for (foreign_class in foreign_classes) {
      signatures <- list(
        list(new_s3_class(native_class), new_s3_class(foreign_class)),
        list(new_s3_class(foreign_class), new_s3_class(native_class))
      )
      for (signature in signatures) {
        existing <- tryCatch(get_method(ops[["+"]], class = signature),
                             error = function(e) NULL)
        if (!is.null(existing)) next
        op <- register_method(
          ops[["+"]], signature, mixed_s7_guard
        )
        ops[["+"]] <- op
      }
    }
  }
  invisible(NULL)
}

ggplot_add_lwplot_guard <- function(object, plot, ...) {
  mixed_s7_guard(object, plot)
}

.register_ggplot_add_s3 <- function() {
  if (!isNamespaceLoaded("ggplot2")) return(invisible(NULL))
  ns <- asNamespace("ggplot2")
  if (!exists("ggplot_add", envir = ns, inherits = FALSE)) {
    return(invisible(NULL))
  }
  for (class in c(
    "lwplot", "lwplot_theme", "lwplot_ggproto", "lwplot_uneval",
    "lwplot_quoted", "lwplot_facet", "lwplot_guides", "lwplot_labels"
  )) {
    registerS3method(
      "ggplot_add", class, ggplot_add_lwplot_guard, envir = ns
    )
  }
  invisible(NULL)
}

.register_element_grob_s3 <- function() {
  if (!isNamespaceLoaded("ggplot2")) return(invisible(NULL))
  ns <- asNamespace("ggplot2")
  if (!exists("element_grob", envir = ns, inherits = FALSE)) {
    return(invisible(NULL))
  }
  for (class in c(
    "lwplot_element_blank", "lwplot_element_line",
    "lwplot_element_rect", "lwplot_element_text"
  )) {
    existing <- tryCatch(
      utils::getS3method("element_grob", class, envir = ns),
      error = function(e) NULL
    )
    if (!is.null(existing) &&
        !identical(environmentName(environment(existing)), "lwplot")) next
    registerS3method(
      "element_grob", class, lwplot_element_grob_foreign, envir = ns
    )
  }
  invisible(NULL)
}

.reload_s3 <- function() {
  .register_gtable_s3()
  .register_ggplot_add_s3()
  .register_element_grob_s3()
  .register_mixed_s7()
  invisible(NULL)
}

.register_gtable_s3 <- function() {
  if (!isNamespaceLoaded("gtable")) return(invisible(NULL))
  registerS3method("as.gtable", "lwplot_gtable",
                   get("as.gtable.lwplot_gtable", envir = asNamespace("lwplot")),
                   envir = asNamespace("gtable"))
  invisible(NULL)
}

.onLoad <- function(...) {
  setHook(packageEvent("gtable", "onLoad"),
          function(...) .register_gtable_s3(), action = "replace")
  setHook(packageEvent("ggplot2", "onLoad"),
          function(...) {
            .register_ggplot_add_s3()
            .register_element_grob_s3()
            .register_mixed_s7()
          }, action = "replace")
  .register_gtable_s3()
  .register_ggplot_add_s3()
  .register_element_grob_s3()
  .register_mixed_s7()
}
