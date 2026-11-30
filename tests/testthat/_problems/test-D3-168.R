# Extracted from test-D3.R:168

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
d3_pooled_sigma <- function(fit1, fit0) {
  fit1 <- getfit(fit1)
  fit0 <- getfit(fit0)
  m <- length(fit1)
  qbar1 <- colMeans(do.call(rbind, lapply(fit1, coef)))
  qbar0 <- colMeans(do.call(rbind, lapply(fit0, coef)))
  k <- length(qbar1) - length(qbar0)
  s2 <- function(f) sum(residuals(f)^2) / nobs(f)
  s2bar1 <- mean(vapply(fit1, s2, numeric(1)))
  s2bar0 <- mean(vapply(fit0, s2, numeric(1)))
  ll <- function(f, beta, s2) {
    y <- model.response(model.frame(f))
    r <- y - model.matrix(f) %*% beta
    -length(y) / 2 * log(2 * pi * s2) - sum(r^2) / (2 * s2)
  }
  dev.M <- mean(-2 * (
    vapply(fit0, logLik, numeric(1)) - vapply(fit1, logLik, numeric(1))
  ))
  dev.L <- mean(-2 * mapply(
    function(f0, f1) ll(f0, qbar0, s2bar0) - ll(f1, qbar1, s2bar1),
    fit0,
    fit1
  ))
  rm <- ((m + 1) / (k * (m - 1))) * (dev.M - dev.L)
  c(Dm = dev.L / (k * (1 + rm)), rm = rm)
}
set.seed(2)
n <- 200
xg <- rnorm(n)
zg <- rnorm(n)
yg <- rbinom(n, 1, plogis(-0.5 + 0.8 * xg))
dg <- data.frame(y = yg, x = xg, z = zg)
g1 <- lapply(1:5, function(i) glm(y ~ x + z, family = binomial, data = dg))
g0 <- lapply(1:5, function(i) glm(y ~ 1, family = binomial, data = dg))
lrt <- anova(g0[[1]], g1[[1]], test = "Chisq")
imp2 <- mice(nhanes2, print = FALSE, m = 10, seed = 219)
fit1 <- with(data = imp2, expr = lm(bmi ~ age + chl + hyp))
fit0 <- with(data = imp2, expr = lm(bmi ~ age))
z7 <- D3(fit1, fit0)
z8 <- mitml::testModels(
  as.mitml.result(fit1),
  as.mitml.result(fit0),
  method = "D3"
)

# test -------------------------------------------------------------------------
ps <- d3_pooled_sigma(fit1, fit0)
expect_equal(unname(ps["Dm"]), unname(z8$test[1]), tolerance = 1e-6)
expect_equal(unname(ps["rm"]), unname(z8$test[5]), tolerance = 1e-6)
expect_false(isTRUE(all.equal(z7$result[1], z8$test[1])))
