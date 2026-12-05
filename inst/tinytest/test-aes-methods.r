library(tinytest)
library(lwplot)

mapping <- aes(col = x, pch = y, min = lower, max = upper)
expect_identical(names(mapping), c("colour", "shape", "ymin", "ymax"))
printed <- capture.output(print(mapping))
expect_true(any(grepl("colour.*-> x", printed)))
expect_true(any(grepl("shape.*-> y", printed)))
structure_output <- capture.output(str(mapping))
expect_true(any(grepl("List of", structure_output)))
expect_true(any(grepl("colour", structure_output)))

subset <- mapping[1]
expect_true(inherits(subset, "uneval"))
expect_identical(names(subset), "colour")
characters <- as.character(mapping)
expect_identical(names(characters), names(mapping))
expect_identical(unname(characters), c("x", "y", "lower", "upper"))

positions <- c("x", "xmin", "xmax", "xend", "xintercept",
  "y", "ymin", "ymax", "yend", "yintercept", "colour")
expect_identical(lwplot:::aes_to_scale(positions),
  c("x", "x", "x", "x", "x", "y", "y", "y", "y", "y", "colour"))
expect_identical(lwplot:::is_position_aes(positions), c(rep(TRUE, 10), FALSE))
expect_error(aes_(x = list(1)), "one-sided formula, call, name, or constant")
string_mapping <- aes_string(x = "x", y = "y")
expect_identical(string_mapping$x, quote(x))
expect_identical(string_mapping$y, quote(y))

expect_error(suppressWarnings(aes_auto(NULL)), "requires data.frame")
auto <- suppressWarnings(aes_auto(data.frame(x = 1, y = 2, colour = "red", other = 3)))
expect_true(inherits(auto, "uneval"))
expect_identical(names(auto), c("colour", "x", "y"))
expect_identical(auto$x, quote(x))
auto_names <- suppressWarnings(aes_auto(c("x", "y", "colour", "other")))
expect_identical(names(auto_names), c("colour", "x", "y"))
auto_explicit <- suppressWarnings(aes_auto(data.frame(x = 1, y = 2), colour = z))
expect_identical(names(auto_explicit), c("x", "y", "colour"))
expect_identical(auto_explicit$colour, quote(z))
