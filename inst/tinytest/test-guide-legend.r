library(tinytest)
library(lwplot)

expect_null(lwplot:::guide_train(guide_legend(), scale_colour_discrete(breaks = NULL)))
discrete <- lwplot:::guide_train(guide_legend(),
  scale_colour_discrete(limits = LETTERS[1:3], breaks = c("A", NA, "C")))
expect_equal(discrete$key$.label, c("A", "C"))
continuous <- lwplot:::guide_train(guide_legend(),
  scale_colour_continuous(limits = c(0, 1), breaks = c(-1, 0, 0.5, 1, 2, NA)))
expect_equal(continuous$key$.label, c("0.0", "0.5", "1.0"))
reversed <- lwplot:::guide_train(guide_legend(reverse = TRUE),
  scale_colour_discrete(limits = LETTERS[1:3]))
expect_identical(reversed$key$.label, rev(LETTERS[1:3]))

first <- guide_legend(override.aes = list(colour = "red", size = 1))
first$key <- data.frame(colour = c("a", "b"), .label = c("A", "B"))
second <- guide_legend(override.aes = list(colour = "blue", shape = 16))
second$key <- data.frame(shape = c(16, 17), .label = c("A", "B"))
expect_warning(merged <- lwplot:::guide_merge(first, second), "Duplicated override.aes")
expect_identical(names(merged$key), c(".label", "colour", "shape"))
expect_identical(merged$override.aes$colour, "red")
expect_identical(merged$override.aes$shape, 16)

df <- data.frame(x = 1:3, y = 1:3, group = LETTERS[1:3])
scale <- scale_colour_discrete(limits = LETTERS[1:3])
matched_guide <- lwplot:::guide_train(guide_legend(override.aes = list(size = 3)), scale)
matched_layer <- geom_point(aes(colour = group), data = df)
matched <- lwplot:::guide_geom(matched_guide, list(matched_layer), aes(x, y, colour = group))
expect_equal(length(matched$geoms), 1)
expect_identical(matched$geoms[[1]]$data$size, rep(3, 3))
excluded_layer <- geom_point(aes(colour = group), data = df, show.legend = FALSE)
expect_null(lwplot:::guide_geom(matched_guide, list(excluded_layer), aes(x, y, colour = group)))
unmatched_layer <- geom_line(aes(x, y), data = df)
expect_null(lwplot:::guide_geom(matched_guide, list(unmatched_layer), aes(x, y)))
forced_layer <- geom_line(aes(x, y), data = df, show.legend = TRUE)
forced <- lwplot:::guide_geom(matched_guide, list(forced_layer), aes(x, y))
expect_equal(length(forced$geoms), 1)
expect_equal(nrow(forced$geoms[[1]]$data), 3)

make_legend <- function(direction, label.position, title.position, byrow, label = TRUE) {
  guide <- guide_legend(
    title = "Group", direction = direction, label.position = label.position,
    title.position = title.position, byrow = byrow, label = label,
    override.aes = list(size = 2)
  )
  trained <- lwplot:::guide_train(guide, scale)
  lwplot:::guide_geom(trained, list(matched_layer), aes(x, y, colour = group))
}

local({
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  for (byrow in c(TRUE, FALSE)) {
    cases <- list(
      list("horizontal", "top", "top"),
      list("horizontal", "bottom", "bottom"),
      list("vertical", "left", "left"),
      list("vertical", "right", "right")
    )
    for (case in cases) {
      guide <- make_legend(case[[1]], case[[2]], case[[3]], byrow)
      gt <- lwplot:::guide_gengrob(guide, theme_grey())
      expect_inherits(gt, "gtable")
      expect_equal(sum(grepl("^key-", gt$layout$name)), 6)
      expect_equal(sum(grepl("^label-", gt$layout$name)), 3)
      expect_true("title" %in% gt$layout$name)
      expect_true("background" %in% gt$layout$name)
    }
  }

  no_label <- lwplot:::guide_gengrob(
    make_legend("vertical", "right", "top", FALSE, label = FALSE), theme_grey())
  label_grobs <- no_label$grobs[grepl("^label-", no_label$layout$name)]
  expect_true(all(vapply(label_grobs, lwplot:::is.zero, logical(1))))

  expression_guide <- make_legend("vertical", "right", "top", FALSE)
  expression_guide$key$.label <- as.expression(list(quote(a), quote(b), quote(c)))
  expect_inherits(lwplot:::guide_gengrob(expression_guide, theme_grey()), "gtable")

  too_small <- make_legend("vertical", "right", "top", FALSE)
  too_small$nrow <- 1
  too_small$ncol <- 1
  expect_error(lwplot:::guide_gengrob(too_small, theme_grey()),
    "needs to be larger")
  invalid <- make_legend("vertical", "invalid", "top", FALSE)
  expect_error(lwplot:::guide_gengrob(invalid, theme_grey()), "label position")
})
