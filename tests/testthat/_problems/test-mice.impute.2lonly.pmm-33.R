# Extracted from test-mice.impute.2lonly.pmm.R:33

# setup ------------------------------------------------------------------------
library(testthat)
test_env <- simulate_test_env(package = "mice", path = "..")
attach(test_env, warn.conflicts = FALSE)

# prequel ----------------------------------------------------------------------
set.seed(66322)
y <- popmis$texp
y[rbinom(length(y), size = 1, prob = 0.5) == 1] <- NA
x <- popmis[, c("pupil", "school", "sex")]
ry <- !is.na(y)
wy1 <- !ry
wy2 <- rep(TRUE, length(y))
wy3 <- rep(FALSE, length(y))
wy4 <- rep(c(TRUE, FALSE), times = c(1, length(y) - 1))
type <- c(1, -2, 1)

# test -------------------------------------------------------------------------
d <- popmis[, c("school", "sex", "texp")]
d$texp[rbinom(nrow(d), size = 1, prob = 0.3) == 1] <- NA
pred <- make.predictorMatrix(d)
pred["texp", "school"] <- -2
imp <- suppressWarnings(
    mice(d, method = c("", "", "2lonly.pmm"), pred = pred, m = 1, maxit = 1, seed = 1, print = FALSE)
  )
