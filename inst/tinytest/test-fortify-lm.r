library(tinytest)
library(lwplot)

model <- stats::lm(mpg ~ wt + cyl, data = mtcars)
influence <- stats::influence(model, do.coef = FALSE)
fortified <- fortify(model)
expect_identical(dim(fortified), dim(model$model) + c(0L, 6L))
expect_identical(names(fortified), c(names(model$model),
  ".hat", ".sigma", ".cooksd", ".fitted", ".resid", ".stdresid"))
expected_model_data <- model$model
attr(expected_model_data, "terms") <- NULL
expect_equal(fortified[names(model$model)], expected_model_data)
expect_equal(fortified$.hat, unname(influence$hat))
expect_equal(fortified$.sigma, unname(influence$sigma))
expect_equal(fortified$.cooksd, unname(stats::cooks.distance(model, influence)))
expect_equal(fortified$.fitted, unname(stats::predict(model)))
expect_equal(fortified$.resid, unname(stats::resid(model)))
expect_equal(fortified$.stdresid, unname(stats::rstandard(model, influence)))

custom <- mtcars
custom$mpg[1] <- NA_real_
model_exclude <- stats::lm(mpg ~ wt + cyl, data = custom, na.action = stats::na.exclude)
fortified_custom <- fortify(model_exclude, custom)
expect_equal(nrow(fortified_custom), nrow(custom))
expect_equal(fortified_custom$.fitted, unname(stats::predict(model_exclude)))
