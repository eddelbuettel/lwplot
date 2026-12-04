#!/usr/bin/Rscript
library(tinytest)
library(lwplot)

x <- xlim(1, 2)
expect_true(inherits(x, "ScaleContinuousPosition"))
expect_identical(x$aesthetics[1], "x")
expect_identical(x$limits, c(1, 2))
expect_identical(x$trans$name, "identity")

reversed <- xlim(2, 1)
expect_identical(reversed$trans$name, "reverse")
partial <- xlim(NA, 2)
expect_identical(partial$limits, c(NA, 2))
expect_identical(partial$trans$name, "identity")
expect_error(xlim(1))

y <- ylim(2, 3)
expect_identical(y$aesthetics[1], "y")
expect_identical(y$limits, c(2, 3))

character_limits <- xlim(c("b", "a"))
expect_true(inherits(character_limits, "ScaleDiscretePosition"))
expect_identical(character_limits$limits, c("b", "a"))

factor_limits <- lwplot:::limits(factor(c("low", "high")), "fill")
expect_true(inherits(factor_limits, "ScaleDiscrete"))
expect_identical(factor_limits$aesthetics, "fill")
expect_identical(factor_limits$limits, c("low", "high"))

dates <- as.Date(c("2020-01-01", "2020-12-31"))
date_limits <- xlim(dates)
expect_true(inherits(date_limits, "ScaleContinuousDate"))
expect_identical(date_limits$trans$name, "date")
expect_equal(as.Date(date_limits$limits, origin = "1970-01-01"), dates)
expect_error(lwplot:::limits(dates[1], "x"))

times <- as.POSIXct("2020-01-01", tz = "UTC") + c(0, 86400)
datetime_limits <- lwplot:::limits(times, "x")
expect_true(inherits(datetime_limits, "ScaleContinuousDatetime"))
expect_identical(datetime_limits$trans$name, "time")
expect_equal(as.numeric(datetime_limits$limits), as.numeric(times))

posixlt_limits <- lwplot:::limits(as.POSIXlt(times), "x")
expect_true(inherits(posixlt_limits, "ScaleContinuousDatetime"))
expect_equal(as.numeric(posixlt_limits$limits), as.numeric(times))
expect_error(lwplot:::limits(as.POSIXlt(times)[1], "x"))

both <- lims(x = c(0, 1), y = c(2, 3))
expect_identical(names(both), c("x", "y"))
expect_identical(both$x$limits, c(0, 1))
expect_identical(both$y$limits, c(2, 3))
expect_error(lims(c(0, 1)), "All arguments must be named")

layer <- expand_limits(x = 0, y = c(1, 9))
expect_true(inherits(layer, "Layer"))
expect_equal(layer$data, data.frame(x = c(0, 0), y = c(1, 9)))
expect_identical(names(layer$mapping), c("x", "y"))
expect_false(layer$inherit.aes)
