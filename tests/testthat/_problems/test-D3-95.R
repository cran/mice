# Extracted from test-D3.R:95

# setup ------------------------------------------------------------------------
library(testthat)
test_env <- simulate_test_env(package = "mice", path = "..")
attach(test_env, warn.conflicts = FALSE)

# prequel ----------------------------------------------------------------------
skip_if_not_installed("mitml")
set.seed(1)
A <- rnorm(100)
B <- 0.1 * A + rnorm(100)
fit1 <- lapply(1:5, function(m) lm(B ~ A))
fit0 <- lapply(1:5, function(m) lm(B ~ 1))
x1 <- structure(
  list(
    `#Df` = c(3, 2),
    LogLik = c(-137.087912980007, -137.516434459951),
    Df = c(NA, -1),
    Chisq = c(NA, 0.857042959888474),
    `Pr(>Chisq)` = c(NA, 0.354567523408569)
  ),
  class = c("anova", "data.frame"),
  row.names = c("1", "2"),
  heading = c("Likelihood ratio test\n", "Model 1: B ~ A\nModel 2: B ~ 1")
)
x2 <- D3(fit1 = fit1, fit0 = fit0)
x3 <- mitml::testModels(fit1, fit0, method = "D3")
imp <- mice(nhanes, print = FALSE, m = 10, seed = 219)
fit1 <- with(data = imp, expr = lm(hyp ~ age + chl))
fit0 <- with(data = imp, expr = lm(hyp ~ 1))
z1 <- D3(fit1, fit0)
z2 <- mitml::testModels(
  as.mitml.result(fit1),
  as.mitml.result(fit0),
  method = "D3"
)

# test -------------------------------------------------------------------------
skip_if_not_installed("broom.mixed")
skip_if_not_installed("lme4")
skip_if_not_installed("pan")
suppressPackageStartupMessages(library(mitml))
library(lme4)
data(studentratings)
fml <- ReadDis + SES ~ ReadAchiev + (1 | ID)
set.seed(26262)
imp_pan <- mitml::panImpute(
    studentratings,
    formula = fml,
    n.burn = 1000,
    n.iter = 100,
    m = 5,
    silent = TRUE
  )
implist <- mitml::mitmlComplete(imp_pan, print = 1:5)
fit0_lmer <- with(implist, lmer(ReadAchiev ~ (1 | ID), REML = FALSE))
fit1_lmer <- with(
    implist,
    lmer(ReadAchiev ~ ReadDis + SES + (1 | ID), REML = FALSE)
  )
z3 <- D3(fit1_lmer, fit0_lmer)
z4 <- mitml::testModels(fit1_lmer, fit0_lmer, method = "D3")
expect_s3_class(z3, "mice.anova")
expect_equal(unname(z3$result[1]), unname(z4$test[1]), tolerance = 1e-6)
expect_equal(unname(z3$result[5]), unname(z4$test[5]), tolerance = 1e-6)
