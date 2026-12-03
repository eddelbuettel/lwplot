#!/usr/bin/Rscript
library(tinytest)
library(lwplot)

a <- data.frame(a = c(1, 1, 2, 2), b = c(1, 2, 1, 1))
b <- data.frame(a = 3)
c <- data.frame(b = 3)
empty <- data.frame()

# test_that("all: no rows and cols gives null layout", {
  expect_equal(lwplot:::layout_grid(list(a)), lwplot:::layout_null())
  expect_equal(lwplot:::layout_wrap(list(a)), lwplot:::layout_null())
# })

# test_that("grid: single row and single col equivalent", {
  row <- lwplot:::layout_grid(list(a), rows = "a")
  col <- lwplot:::layout_grid(list(a), cols = "a")

  expect_equal(row$ROW, 1:2)
  expect_equal(row$ROW, col$COL)
  expect_equal(row[c("PANEL", "a")], col[c("PANEL", "a")])

  row <- lwplot:::layout_grid(list(a, b), rows = "a")
  col <- lwplot:::layout_grid(list(a, b), cols = "a")

  expect_equal(row$ROW, 1:3)
  expect_equal(row$ROW, col$COL)
  expect_equal(row[c("PANEL", "a")], col[c("PANEL", "a")])
# })

# test_that("grid: includes all combinations", {
  d <- data.frame(a = c(1, 2), b = c(2, 1))
  all <- lwplot:::layout_grid(list(d), rows = "a", cols = "b")

  expect_equal(nrow(all), 4)
# })

# test_that("wrap and grid equivalent for 1d data", {
  rowg <- lwplot:::layout_grid(list(a), rows = "a")
  roww <- lwplot:::layout_wrap(list(a), "a", ncol = 1)
  expect_equal(roww, rowg)

  colg <- lwplot:::layout_grid(list(a), cols = "a")
  colw <- lwplot:::layout_wrap(list(a), "a", nrow = 1)
  expect_equal(colw, colg)
# })

# test_that("grid: crossed rows/cols create no more combinations than necessary", {
  one <- lwplot:::layout_grid(list(a), "a", "b")
  expect_equal(nrow(one), 4)

  one_a <- lwplot:::layout_grid(list(a, empty), "a", "b")
  expect_equal(nrow(one_a), 4)

  two <- lwplot:::layout_grid(list(a, b), "a", "b")
  expect_equal(nrow(two), 4 + 2)

  three <- lwplot:::layout_grid(list(a, b, c), "a", "b")
  expect_equal(nrow(three), 9)

  four <- lwplot:::layout_grid(list(b, c), "a", "b")
  expect_equal(nrow(four), 1)
# })

# test_that("grid: nested rows/cols create no more combinations than necessary", {
  one <- lwplot:::layout_grid(list(mpg), c("drv", "cyl"))
  expect_equal(one$PANEL, factor(1:9))
  expect_equal(one$ROW, 1:9)
# })

# test_that("grid: margins add correct combinations", {
  one <- lwplot:::layout_grid(list(a), "a", "b", margins = TRUE)
  expect_equal(nrow(one), 4 + 2 + 2 + 1)
# })

# test_that("wrap: as.table reverses rows", {
  one <- lwplot:::layout_wrap(list(a), "a", ncol = 1, as.table = FALSE)
  expect_equal(one$ROW, c(2, 1))

  two <- lwplot:::layout_wrap(list(a), "a", nrow = 1, as.table = FALSE)
  expect_equal(two$ROW, c(1, 1))
# })

# test_that("grid: as.table reverses rows", {
  one <- lwplot:::layout_grid(list(a), "a", as.table = FALSE)
  expect_equal(as.character(one$a), c("2", "1"))

  two <- lwplot:::layout_grid(list(a), "a", as.table = TRUE)
  expect_equal(as.character(two$a), c("1", "2"))
# })

# Drop behaviour -------------------------------------------------------------

a2 <- data.frame(
  a = factor(1:3, levels = 1:4),
  b = factor(1:3, levels = 4:1)
)

# test_that("layout_wrap: drop = FALSE preserves unused levels", {
  wrap_a <- lwplot:::layout_wrap(list(a2), "a", drop = FALSE)
  expect_equal(nrow(wrap_a), 4)
  expect_equal(as.character(wrap_a$a), as.character(1:4))

  wrap_b <- lwplot:::layout_wrap(list(a2), "b", drop = FALSE)
  expect_equal(nrow(wrap_b), 4)
  expect_equal(as.character(wrap_b$b), as.character(4:1))

# })

# test_that("layout_grid: drop = FALSE preserves unused levels", {
  grid_a <- lwplot:::layout_grid(list(a2), "a", drop = FALSE)
  expect_equal(nrow(grid_a), 4)
  expect_equal(as.character(grid_a$a), as.character(1:4))

  grid_b <- lwplot:::layout_grid(list(a2), "b", drop = FALSE)
  expect_equal(nrow(grid_b), 4)
  expect_equal(as.character(grid_b$b), as.character(4:1))

  grid_ab <- lwplot:::layout_grid(list(a2), "a", "b", drop = FALSE)
  expect_equal(nrow(grid_ab), 16)
  expect_equal(as.character(grid_ab$a), as.character(rep(1:4, each = 4)))
  expect_equal(as.character(grid_ab$b), as.character(rep(4:1, 4)))

# })

# Missing behaviour ----------------------------------------------------------

a3 <- data.frame(
  a = c(1:3, NA),
  b = factor(c(1:3, NA)),
  c = factor(c(1:3, NA), exclude = NULL)
)

# test_that("missing values get a panel", {
  wrap_a <- lwplot:::layout_wrap(list(a3), "a")
  wrap_b <- lwplot:::layout_wrap(list(a3), "b")
  wrap_c <- lwplot:::layout_wrap(list(a3), "c")
  grid_a <- lwplot:::layout_grid(list(a3), "a")
  grid_b <- lwplot:::layout_grid(list(a3), "b")
  grid_c <- lwplot:::layout_grid(list(a3), "c")

  expect_equal(nrow(wrap_a), 4)
  expect_equal(nrow(wrap_b), 4)
  expect_equal(nrow(wrap_c), 4)
  expect_equal(nrow(grid_a), 4)
  expect_equal(nrow(grid_b), 4)
  expect_equal(nrow(grid_c), 4)
# })
