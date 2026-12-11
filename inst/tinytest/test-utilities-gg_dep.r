#!/usr/bin/Rscript
library(tinytest)
library(lwplot)

# base behaviour is message
expect_stdout(gg_dep("0.0.5", "foo"))

# no output on tie
expect_silent(gg_dep("0.0.5", "foo", as.package_version("0.0.5")))
# message when patch version differs
expect_stdout(gg_dep("0.0.5", "foo", as.package_version("0.0.4")))
# warning when minor version differs
expect_warning(gg_dep("0.0.5", "foo", as.package_version("0.1.5")))
# error when when major version differs
expect_error(gg_dep("0.0.5", "foo", as.package_version("1.0.5")))
# error when when minor version two or more different
expect_error(gg_dep("0.0.5", "foo", as.package_version("0.2.5")))
