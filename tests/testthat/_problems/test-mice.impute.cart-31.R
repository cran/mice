# Extracted from test-mice.impute.cart.R:31

# setup ------------------------------------------------------------------------
library(testthat)
test_env <- simulate_test_env(package = "mice", path = "..")
attach(test_env, warn.conflicts = FALSE)

# prequel ----------------------------------------------------------------------
xname <- c("age", "hgt", "wgt")
br <- boys[c(1:10, 101:110, 501:510, 601:620, 701:710), ]
r <- stats::complete.cases(br[, xname])
x <- br[r, xname]
y <- br[r, "tv"]
ry <- !is.na(y)
wy2 <- rep(TRUE, length(y))
wy3 <- rep(FALSE, length(y))
set.seed(1)
n <- 100
xf <- cbind(x1 = rnorm(n), x2 = rnorm(n))
yf <- factor(c("a", "b", "c")[1 + (xf[, 1] + rnorm(n) > 0) + (xf[, 2] > 1)])
yf[sample(n, 15)] <- NA
ryf <- !is.na(yf)

# test -------------------------------------------------------------------------
imp <- mice.impute.cart(yf, ryf, xf)
expect_s3_class(imp, "factor")
expect_identical(levels(imp), levels(yf))
