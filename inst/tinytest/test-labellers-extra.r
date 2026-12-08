#!/usr/bin/Rscript
library(tinytest)
library(lwplot)
library(grid)

render <- function(p) {
  g <- ggplot_gtable(ggplot_build(p))
  grDevices::pdf(nullfile())
  on.exit(grDevices::dev.off())
  grid.draw(g)
  invisible(g)
}

# facet-labels: labellers ---------------------------------------------------

# plain function labeller
render(ggplot(mtcars, aes(wt, mpg)) + geom_point() +
  facet_grid(cyl ~ ., labeller = toupper))
# parsed (plotmath) labels
render(ggplot(mtcars, aes(wt, mpg)) + geom_point() +
  facet_grid(cyl ~ ., labeller = label_parsed))
# blank strip text -> zeroGrob
render(ggplot(mtcars, aes(wt, mpg)) + geom_point() + facet_grid(cyl ~ .) +
  theme(strip.text = element_blank()))

expect_equal(label_context(list(var1 = "a")), label_value(list(var1 = "a")))
expect_equal(label_context(list(var1 = "a", var2 = "b")),
  label_both(list(var1 = "a", var2 = "b")))

wrapped <- label_wrap_gen(width = 10)(list(var1 = "aa bb cc dd ee ff gg hh ii jj"))
expect_true(any(grepl("\n", wrapped[[1]])))

expect_equal(lwplot:::find_names(quote(alpha + beta)), c("alpha", "beta"))
expect_equal(lwplot:::find_names(quote(x)), "x")
expect_error(lwplot:::resolve_labeller(NULL, NULL, list()), "Supply one of rows or cols")

expect_equal(lwplot:::adjust_angle(NULL), -90)
expect_equal(lwplot:::adjust_angle(0), 180)
expect_equal(lwplot:::adjust_angle(200), 20)
expect_equal(lwplot:::adjust_angle(181), 1)

f_collapse <- labeller(var1 = label_both, .multi_line = FALSE)
out_collapse <- f_collapse(list(var1 = c("a", "b"), var2 = c("c", "d")))
expect_true(all(!grepl("\n", unlist(out_collapse))))

expect_warning(labeller(var1 = label_both, keep.as.numeric = TRUE), "deprecated")

expect_equal(lwplot:::as_labeller(toupper)(list(cyl = c("4", "6"))),
  label_value(list(cyl = c("4", "6"))))
expect_equal(lwplot:::as_labeller(c("4" = "four", "6" = "six"))(list(cyl = c("4", "6"))),
  list(cyl = c("four", "six")))

# label_bquote via facets: cols expr, rows-NULL fallback, deprecated x
render(ggplot(mtcars, aes(wt, mpg)) + geom_point() +
  facet_grid(. ~ cyl, labeller = label_bquote(cols = .(cyl))))
render(ggplot(mtcars, aes(wt, mpg)) + geom_point() +
  facet_grid(cyl ~ ., labeller = label_bquote(rows = NULL, cols = .(cyl))))
expect_warning(
  render(ggplot(mtcars, aes(wt, mpg)) + geom_point() +
    facet_grid(cyl ~ ., labeller = label_bquote(rows = .(x)))),
  "Referring to `x` is deprecated")
