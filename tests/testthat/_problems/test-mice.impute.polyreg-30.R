# Extracted from test-mice.impute.polyreg.R:30

# setup ------------------------------------------------------------------------
library(testthat)
test_env <- simulate_test_env(package = "mice", path = "..")
attach(test_env, warn.conflicts = FALSE)

# prequel ----------------------------------------------------------------------
set.seed(1)
n <- 100
x <- cbind(x1 = rnorm(n), x2 = rnorm(n))
y <- factor(c("a", "b", "c")[1 + (x[, 1] + rnorm(n) > 0) + (x[, 2] > 1)])
y[sample(n, 15)] <- NA
ry <- !is.na(y)
wy2 <- rep(TRUE, n)
wy3 <- rep(FALSE, n)
y2 <- factor(ifelse(x[, 1] + rnorm(n) > 0, "no", "yes"))
y2[sample(n, 10)] <- NA
ry2 <- !is.na(y2)

# test -------------------------------------------------------------------------
imp <- mice.impute.polyreg(y2, ry2, x)
expect_s3_class(imp, "factor")
expect_identical(levels(imp), levels(y2))
