library(tinytest)
library(lwplot)

x <- c("a", "b")
expect_identical(lwplot:::revalue(x, NULL), x)
expect_warning(lwplot:::rename(list(a = 1, b = 2), c(a = "A"), warn_missing = TRUE),
  "not present")
empty_df <- lwplot:::quickdf(list())
expect_true(is.data.frame(empty_df))
expect_equal(nrow(empty_df), 0)
unnamed_df <- lwplot:::quickdf(list(1:2, 3:4))
expect_identical(names(unnamed_df), c("X1", "X2"))

expect_identical(lwplot:::id_var(integer()), structure(integer(), n = 0L))
identified <- structure(c(1L, 1L), n = 1L)
expect_identical(lwplot:::id_var(identified), identified)
expect_identical(lwplot:::id(list()), structure(integer(), n = 0L))
expect_identical(lwplot:::id(list(c("a", "b"), c("x", "x")), drop = TRUE),
  structure(1:2, n = 2L))
expect_null(lwplot:::rbind_fill(NULL, NULL))
filled <- lwplot:::rbind_fill(data.frame(a = 1), data.frame(b = 2))
expect_identical(names(filled), c("a", "b"))
expect_equal(filled$a, c(1, NA))
expect_equal(filled$b, c(NA, 2))
empty_input <- data.frame(x = integer())
expect_identical(lwplot:::ddply(empty_input, "x", identity), empty_input)
expect_identical(lwplot:::ddply(data.frame(x = 1:2), "x", function(d) NULL), data.frame())

expect_identical(lwplot:::llply(1:2), as.list(1:2))
expect_identical(lwplot:::laply(list(a = 1, b = 2)), c(a = 1, b = 2))
expect_equal(lwplot:::laply(list(1, 2), function(x) x + 1), c(2, 3))
expect_equal(lwplot:::alply(data.frame(x = 1:2), 1, function(d) d$x), list(1L, 2L))
expect_equal(lwplot:::mlply(data.frame(x = 1:2, y = 3:4), function(x, y) x + y),
  list(4L, 6L))
count_data <- data.frame(g = c("a", "a", "b"), w = c(1, 2, 4))
expect_equal(lwplot:::count(count_data, "g", "w"),
  data.frame(g = c("a", "b"), freq = c(3, 4)))
expect_equal(lwplot:::arrange(data.frame(x = c(2, 1, 3)), -x)$x, c(3, 2, 1))

name_quoted <- lwplot:::as_quoted(quote(x))
expect_true(inherits(name_quoted, "quoted"))
expect_identical(name_quoted[[1]], quote(x))
formula_quoted <- lwplot:::as_quoted(~x + y)
expect_equal(length(formula_quoted), 2)
expect_identical(formula_quoted[[1]], quote(x))
expect_identical(formula_quoted[[2]], quote(y))
call_quoted <- lwplot:::as_quoted(quote(c(x, y)))
expect_equal(length(call_quoted), 2)
expect_identical(call_quoted[[1]], quote(x))
expect_identical(call_quoted[[2]], quote(y))
minus_quoted <- lwplot:::as_quoted(~x - y)
expect_equal(length(minus_quoted), 1)
expect_identical(minus_quoted[[1]], quote(x - y))
named_quoted <- structure(list(a = quote(x), b = quote(y)),
  class = c("lwplot_quoted", "quoted"), env = globalenv())
expect_identical(names(named_quoted), c("a", "b"))
subset_quoted <- named_quoted[]
expect_true(inherits(subset_quoted, "quoted"))
expect_identical(attr(subset_quoted, "env"), globalenv())
expect_identical(lwplot:::eval_quoted(1:2, envir = data.frame(a = 1, b = 2)),
  data.frame(a = 1, b = 2))
local({
  x <- 42
  quoted <- lwplot:::as_quoted("x")
  expect_identical(lwplot:::eval_quoted(quoted), list(x = 42))
})
