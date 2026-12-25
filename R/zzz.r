
.reload_s3 <- function() {
  env <- asNamespace("lwplot")
  for (cls in c("ggproto", "ggproto_parent")) {
    registerS3method("$", cls, env[[paste0("$.", cls)]], env)
  }
  registerS3method("[[", "ggproto", env$`[[.ggproto`, env)
  registerS3method("as.list", "ggproto", env$`as.list.ggproto`, env)
  registerS3method("format", "ggproto", env$`format.ggproto`, env)
  registerS3method("format", "ggproto_method", env$`format.ggproto_method`, env)
  registerS3method("print", "ggproto", env$`print.ggproto`, env)
  registerS3method("print", "ggproto_method", env$`print.ggproto_method`, env)
  registerS3method("+", "lwplot", env$`+.lwplot`, env)
  registerS3method("+", "lwplot_theme", env$`+.lwplot_theme`, env)
  registerS3method("+", "theme", env$`+.theme`, env)
  registerS3method("+", "ggplot", env$`+.ggplot`, env)
  registerS3method("ggplot", "data.frame", env$`ggplot.data.frame`, env)
  registerS3method("ggplot", "default", env$`ggplot.default`, env)
  registerS3method("print", "ggplot", env$`print.ggplot`, env)
  registerS3method("print", "lwplot", env$`print.lwplot`, env)
  registerS3method("print", "lwplot_theme", env$`print.lwplot_theme`, env)
  registerS3method("plot", "ggplot", env$`plot.ggplot`, env)
  registerS3method("plot", "lwplot", env$`plot.lwplot`, env)
  registerS3method("summary", "ggplot", env$`summary.ggplot`, env)
  registerS3method("summary", "lwplot", env$`summary.lwplot`, env)
  registerS3method("grid.draw", "lwplot", env$`grid.draw.lwplot`, env)
  # gtable S3 methods (same pattern as ggproto)
  for (gen in c("dim", "dimnames", "dimnames<-", "cbind", "rbind", "[")) {
    registerS3method(gen, "gtable", env[[paste0(gen, ".gtable")]], env)
  }
  registerS3method("makeContext", "gtable", env$`makeContext.gtable`, env)
  registerS3method("makeContent", "gtable", env$`makeContent.gtable`, env)
  registerS3method("widthDetails", "gtable", env$`widthDetails.gtable`, env)
  registerS3method("heightDetails", "gtable", env$`heightDetails.gtable`, env)
  invisible(NULL)
}
.onAttach <- function(...) {
  ## if (!interactive() || stats::runif(1) > 0.1) return()

  ## tips <- c(
  ##   "Need help? Try the ggplot2 mailing list: http://groups.google.com/group/ggplot2.",
  ##   "Find out what's changed in ggplot2 at http://github.com/hadley/ggplot2/releases.",
  ##   "Use suppressPackageStartupMessages() to eliminate package startup messages.",
  ##   "Stackoverflow is a great place to get help: http://stackoverflow.com/tags/ggplot2.",
  ##   "Need help getting started? Try the cookbook for R: http://www.cookbook-r.com/Graphs/",
  ##   "Want to understand how all the pieces fit together? Buy the ggplot2 book: http://ggplot2.org/book/"
  ## )

  ## tip <- sample(tips, 1)
  ## packageStartupMessage(paste(strwrap(tip), collapse = "\n"))
}
