library(tinytest)
library(lwplot)

expect_equal(grid::widthDetails(zeroGrob()), grid::unit(0, "cm"))
expect_equal(grid::heightDetails(zeroGrob()), grid::unit(0, "cm"))
expect_error(autoplot(1:3), "Objects of type integer not supported")
