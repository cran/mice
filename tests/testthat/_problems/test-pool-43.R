# Extracted from test-pool.R:43

# setup ------------------------------------------------------------------------
library(testthat)
test_env <- simulate_test_env(package = "mice", path = "..")
attach(test_env, warn.conflicts = FALSE)

# prequel ----------------------------------------------------------------------
suppressWarnings(RNGversion("3.5.0"))
imp <- mice(nhanes2, print = FALSE, maxit = 2, seed = 121, use.matcher = TRUE)
fit <- with(imp, lm(bmi ~ chl + age + hyp))
est <- pool(fit)
mn <- c(18.76175, 0.05359003, -4.573652, -6.635969, 2.163629)
se <- c(4.002796, 0.02235067, 2.033986, 2.459769, 2.02898)

# test -------------------------------------------------------------------------
skip_if_not_installed("mitml")
imp <- mice(nhanes2, print = FALSE, m = 10, seed = 219)
fit0 <- with(data = imp, expr = glm(hyp == "yes" ~ 1, family = binomial))
fit1 <- with(
    data = imp,
    expr = glm(hyp == "yes" ~ chl + bmi, family = binomial)
  )
expect_false(is.na(D1(fit1, fit0)$result["P(>F)"]))
expect_false(is.na(D3(fit1, fit0)$result["P(>F)"]))
