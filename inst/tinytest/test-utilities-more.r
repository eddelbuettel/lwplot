library(tinytest)
library(lwplot)

expect_identical(alpha(character()), character())
expect_error(lwplot:::check_required_aesthetics(c("x", "y"), "x", "geom_test"),
  "geom_test requires the following missing aesthetics: y")
expect_null(lwplot:::try_require("stats", "sd"))
expect_error(lwplot:::try_require("lwplot.package.that.does.not.exist", "test"),
  "required for `test`")
expect_null(should_stop(stop("expected error")))
expect_error(should_stop("not an error"), "No error!")
expect_equal(lwplot:::rescale01(c(2, 4, 6)), c(0, 0.5, 1))
expect_identical(lwplot:::deparse2(quote(x)), "x")
long_expression <- quote(function(x) {
  y <- x + 1
  y + 2
})
expect_identical(lwplot:::deparse2(long_expression),
  paste0(deparse(long_expression, backtick = TRUE)[1], "..."))
expect_message(lwplot:::message_wrap("coverage", " test"), "coverage test")
