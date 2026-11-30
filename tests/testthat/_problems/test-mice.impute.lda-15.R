# Extracted from test-mice.impute.lda.R:15

# setup ------------------------------------------------------------------------
library(testthat)
test_env <- simulate_test_env(package = "mice", path = "..")
attach(test_env, warn.conflicts = FALSE)

# prequel ----------------------------------------------------------------------
skip_if_not_installed("MASS")
set.seed(1)
n <- 100
x <- cbind(x1 = rnorm(n), x2 = rnorm(n))
y <- factor(c("a", "b", "c")[1 + (x[, 1] + rnorm(n) > 0) + (x[, 2] > 1)])
y[sample(n, 15)] <- NA
ry <- !is.na(y)
wy2 <- rep(TRUE, n)
wy3 <- rep(FALSE, n)

# test -------------------------------------------------------------------------
expect_length(mice.impute.lda(y, ry, x), sum(!ry))
expect_length(mice.impute.lda(y, ry, x, wy = wy2), sum(wy2))
expect_length(mice.impute.lda(y, ry, x, wy = wy3), sum(wy3))
