#!/usr/bin/Rscript
library(tinytest)
library(lwplot)

# gradientn colours / colors alias ------------------------------------------
# Complements test-scale-variants.r by covering both argument spellings
# for both colour and fill scales.

g1 <- scale_colour_gradientn(colours = c("red", "white", "blue"))
g2 <- scale_colour_gradientn(colors = c("red", "white", "blue"))
expect_equal(g1$palette(5), g2$palette(5))
g3 <- scale_fill_gradientn(colours = c("red", "white", "blue"))
expect_equal(g3$palette(5), g1$palette(5))
