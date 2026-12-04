#!/usr/bin/Rscript
library(tinytest)
library(lwplot)

# test_that("stringsAsFactors doesn't affect results", {

    dat.character <- data.frame(x = letters[5:1], y = 1:5, stringsAsFactors = FALSE)
    dat.factor <- data.frame(x = letters[5:1], y = 1:5, stringsAsFactors = TRUE)

    base <- ggplot(mapping = aes(x, y)) + geom_point()
    xlabels <- function(x) x$panel$ranges[[1]]$x.labels

    built.character <- ggplot_build(base %+% dat.character)
    built.factor <- ggplot_build(base %+% dat.factor)

    expect_equal(xlabels(built.character), letters[1:5])
    expect_equal(xlabels(built.factor), letters[1:5])
# })
