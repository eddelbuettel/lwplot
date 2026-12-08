#!/usr/bin/Rscript
library(tinytest)
library(lwplot)

# interleave / cunion -----------------------------------------------------------

df_a <- data.frame(a = 1:3)
df_b <- data.frame(b = 4:6, a = 7:9)
cu <- lwplot:::cunion(df_a, df_b)
expect_equal(names(cu), c("a", "b"))
expect_equal(cu$a, 1:3)
expect_equal(lwplot:::cunion(df_a, data.frame()), df_a)
expect_equal(lwplot:::cunion(data.frame(), df_b), df_b)

il <- lwplot:::interleave(1:3, 4:6)
expect_equal(il, c(1, 4, 2, 5, 3, 6))
il2 <- lwplot:::interleave(c(10, 20), 5)
expect_equal(il2, c(10, 5, 20, 5))
expect_error(lwplot:::interleave(1:2, 1:3), "length")
