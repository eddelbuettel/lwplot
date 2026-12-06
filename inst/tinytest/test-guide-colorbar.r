library(tinytest)
library(lwplot)

expect_null(lwplot:::guide_train(guide_colorbar(),
  scale_colour_continuous(limits = c(0, 1), breaks = NULL)))

fallback <- guide_colorbar(nbin = 1)
fallback_scale <- scale_colour_continuous(limits = c(0.11, 0.19), breaks = c(0.11, 0.19))
fallback_trained <- lwplot:::guide_train(fallback, fallback_scale)
expect_equal(fallback_trained$bar$value, c(0.11, 0.19))
expect_identical(lwplot:::guide_merge(fallback_trained, guide_colorbar()), fallback_trained)
expect_identical(lwplot:::guide_geom(fallback_trained), fallback_trained)

train_bar <- function(direction = "vertical", raster = TRUE, ticks = TRUE,
                      label = TRUE, label.position = NULL, title.position = "top") {
  guide <- guide_colorbar(
    title = "Value", direction = direction, raster = raster, ticks = ticks,
    label = label, label.position = label.position, title.position = title.position,
    nbin = 5, barwidth = 5, barheight = 5, default.unit = "mm"
  )
  scale <- scale_colour_continuous(limits = c(0, 4), breaks = c(0, 2, 4),
    labels = c("low", "mid", "high"))
  lwplot:::guide_train(guide, scale)
}

named_grob <- function(gt, name) {
  gt$grobs[[which(gt$layout$name == name)[1]]]
}

local({
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  cases <- list(
    list("horizontal", "top", "top", TRUE),
    list("horizontal", "bottom", "bottom", FALSE),
    list("vertical", "left", "left", FALSE),
    list("vertical", "right", "right", TRUE)
  )
  for (case in cases) {
    direction <- case[[1]]
    label_position <- case[[2]]
    title_position <- case[[3]]
    raster <- case[[4]]
    trained <- train_bar(direction = direction, raster = raster,
      label.position = label_position, title.position = title_position)
    gt <- lwplot:::guide_gengrob(trained, theme_grey())
    expect_inherits(gt, "gtable")
    expect_true(all(c("background", "bar", "label", "title", "ticks") %in% gt$layout$name))
    expect_inherits(named_grob(gt, "bar"), if (raster) "rastergrob" else "rect")
    expect_inherits(named_grob(gt, "label"), "text")
    expect_inherits(named_grob(gt, "title"), "text")
    expect_inherits(named_grob(gt, "ticks"), "segments")
  }

  no_marks <- train_bar(direction = "horizontal", raster = FALSE,
    ticks = FALSE, label = FALSE, label.position = "bottom", title.position = "top")
  no_marks_gt <- lwplot:::guide_gengrob(no_marks, theme_grey())
  expect_true(lwplot:::is.zero(named_grob(no_marks_gt, "label")))
  expect_true(lwplot:::is.zero(named_grob(no_marks_gt, "ticks")))

  expression_bar <- train_bar(direction = "vertical", label.position = "right",
    title.position = "top")
  expression_bar$key$.label <- list(quote(x^2), quote(y^2), quote(z^2))
  expression_gt <- lwplot:::guide_gengrob(expression_bar, theme_grey())
  expect_inherits(named_grob(expression_gt, "label"), "text")
})

expect_error(local({
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  lwplot:::guide_gengrob(train_bar(direction = "horizontal",
    label.position = "left"), theme_grey())
}), "label position")
expect_error(local({
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  lwplot:::guide_gengrob(train_bar(direction = "vertical",
    label.position = "top"), theme_grey())
}), "label position")
