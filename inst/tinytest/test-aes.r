#!/usr/bin/Rscript
library(tinytest)
library(lwplot)

# test_that("aes() captures input expressions", {
  out <- aes(mpg, wt + 1)
  expect_equal(out$x, quote(mpg))
  expect_equal(out$y, quote(wt + 1))
# })

# test_that("aes_q() uses quoted calls and formulas", {
  out <- aes_q(quote(mpg), ~ wt + 1)
  expect_equal(out$x, quote(mpg))
  expect_equal(out$y, quote(wt + 1))
# })

# test_that("aes_string() parses strings", {
  expect_equal(aes_string("a + b")$x, quote(a + b))
# })

# test_that("aes_string() doesn't parse non-strings", {
  local({
    old <- options(OutDec = ",")
    on.exit(options(old))

    expect_equal(aes_string(0.4)$x, 0.4)
  })
# })

# test_that("aes_q() & aes_string() preserves explicit NULLs", {
  expect_equal(aes_q(NULL), aes(NULL))
  expect_equal(aes_q(x = NULL), aes(NULL))
  expect_equal(aes_q(colour = NULL), aes(colour = NULL))

  expect_equal(aes_string(NULL), aes(NULL))
  expect_equal(aes_string(x = NULL), aes(NULL))
  expect_equal(aes_string(colour = NULL), aes(colour = NULL))
# })

# test_that("aes_all() converts strings into mappings", {
  expect_equal(
    aes_all(c("x", "y", "col", "pch")),
    aes(x, y, colour = col, shape = pch)
  )
# })

# test_that("aes evaluated in environment where plot created", {
  df <- data.frame(x = 1, y = 1)
  p <- ggplot(df, aes(foo, y)) + geom_point()

  # Accessing an undefined variable should result in error
  expect_error(layer_data(p), "'foo' not found")

  # Once it's defined we should get it back
  foo <- 0
  expect_equal(layer_data(p)$x, 0)

  # And regular variable shadowing should work
  f <- function() {
    foo <- 10
    ggplot(df, aes(foo, y)) + geom_point()
  }
  expect_equal(layer_data(f())$x, 10)
# })

# aes() names unnamed aesthetics beyond x/y -------------------------------

out <- aes(wt, mpg, cyl)
expect_equal(names(out), c("x", "y", "cyl"))
expect_equal(out$x, quote(wt))
expect_equal(out$cyl, quote(cyl))

out <- aes(wt, mpg, col = cyl)
expect_equal(names(out), c("x", "y", "colour"))

out <- aes(wt, mpg)
expect_equal(names(out), c("x", "y"))

# unnamed aesthetics are no longer dropped, so stat_contour() finds z
dfa <- expand.grid(x = 1:3, y = 1:3)
dfa$z <- as.vector(matrix(c(1, 2, 3, 4, 5, 6, 7, 8, 9), 3, 3))
built <- ggplot_build(ggplot(dfa, aes(x, y, z)) + stat_contour())
expect_true(nrow(built$data[[1]]) > 0)

# aes_() and aes_string() name unnamed aesthetics too -----------------------

out <- aes_(quote(wt), quote(mpg), quote(cyl))
expect_true(all(c("x", "y", "cyl") %in% names(out)))
expect_equal(length(out), 3L)
expect_equal(out$cyl, quote(cyl))

out <- aes_string("wt", "mpg", "cyl")
expect_true(all(c("x", "y", "cyl") %in% names(out)))
expect_equal(length(out), 3L)
expect_equal(out$cyl, quote(cyl))
