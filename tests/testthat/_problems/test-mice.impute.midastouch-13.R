# Extracted from test-mice.impute.midastouch.R:13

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

# test -------------------------------------------------------------------------
expect_length(mice.impute.midastouch(y, ry, x), sum(!ry))
expect_length(mice.impute.midastouch(y, ry, x, wy = wy2), sum(wy2))
expect_length(mice.impute.midastouch(y, ry, x, wy = wy3), sum(wy3))
