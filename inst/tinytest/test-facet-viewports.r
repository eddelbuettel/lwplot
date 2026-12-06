library(tinytest)
library(lwplot)

grobs <- list(
  panel = matrix(list(grid::rectGrob(), grid::rectGrob()), nrow = 1, ncol = 2),
  strip = matrix(list(grid::textGrob("a")), nrow = 1, ncol = 1)
)
assigned <- lwplot:::assign_viewports(grobs)
expect_true(is.list(assigned))
expect_equal(length(assigned), 3)
expect_true(all(vapply(assigned, grid::is.grob, logical(1))))
expect_true(grepl("panel", assigned[[1]]$name, fixed = TRUE))
expect_true(grepl("panel", assigned[[2]]$name, fixed = TRUE))
expect_true(grepl("strip", assigned[[3]]$name, fixed = TRUE))
expect_true(grepl("panel_1_1", as.character(assigned[[1]]$vp), fixed = TRUE))
expect_true(grepl("panel_1_2", as.character(assigned[[2]]$vp), fixed = TRUE))
expect_true(grepl("strip_1_1", as.character(assigned[[3]]$vp), fixed = TRUE))

viewports <- lwplot:::setup_viewports("panel", data.frame(x = 1:2, y = 1:2),
  offset = c(1, 2), clip = "off")
expect_equal(length(viewports), 4)
expect_identical(viewports[[1]]$name, "panel_1_1")
expect_equal(as.numeric(viewports[[1]]$layout.pos.row), c(2, 2))
expect_equal(as.numeric(viewports[[1]]$layout.pos.col), c(3, 3))
expect_identical(viewports[[4]]$name, "panel_2_2")
expect_equal(as.numeric(viewports[[4]]$layout.pos.row), c(3, 3))
expect_equal(as.numeric(viewports[[4]]$layout.pos.col), c(4, 4))
expect_identical(lwplot:::vp_name(2, 3, "panel"), "panel_2_3")
expect_identical(as.character(lwplot:::vp_path(2, 3, "panel")), "panels::panel_2_3")
