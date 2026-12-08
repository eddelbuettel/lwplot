#!/usr/bin/Rscript
library(tinytest)
library(lwplot)

# stat_summary_bin default summary -----------------------------------------

expect_message(
  ggplot_build(ggplot(mtcars, aes(factor(cyl), mpg)) + stat_summary_bin()),
  "mean_se")
