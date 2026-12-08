#!/usr/bin/Rscript
library(tinytest)
library(lwplot)

# geom_dotplot messages -----------------------------------------------------

expect_message(geom_dotplot(position = "stack"), "stackgroups")
expect_message(geom_dotplot(stackgroups = TRUE, method = "dotdensity",
  binpositions = "bygroup"), "binpositions")

# densitybin ---------------------------------------------------------------

db <- lwplot:::densitybin(x = c(1, 2, 2, 3, 5))
expect_true(nrow(db) > 0)
expect_true(all(c("bin", "bincenter", "weight") %in% names(db)))
expect_equal(lwplot:::densitybin(x = numeric(0)), data.frame())
