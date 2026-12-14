# No mitml dependency: equivalent Gaussian models provide an independent check.
test_that("D3 agrees for weighted lm and Gaussian identity-link glm", {
  imp <- mice(nhanes, m = 2, maxit = 1, seed = 1, printFlag = FALSE)
  for (w in list(rep(1, 25), rep(2, 25), c(rep(1, 15), rep(2, 10)))) {
    lm1 <- with(imp, lm(bmi ~ age + chl, weights = w))
    lm0 <- with(imp, lm(bmi ~ 1, weights = w))
    gl1 <- with(imp, glm(bmi ~ age + chl, family = gaussian, weights = w))
    gl0 <- with(imp, glm(bmi ~ 1, family = gaussian, weights = w))
    expect_equal(D3(gl1, gl0)$result, D3(lm1, lm0)$result, tolerance = 1e-7)
  }
})

test_that("D3 evaluates a weighted Gaussian model at its own MLE correctly", {
  set.seed(42)
  d <- data.frame(x = rnorm(50), y = rnorm(50), w = rep(c(1, 2), 25))
  fits <- list(
    lm(y ~ x, data = d, weights = w),
    glm(y ~ x, data = d, weights = w, family = gaussian)
  )
  for (fit in fits) {
    pars <- mice:::d3.pars(fit)
    expected_sigma2 <- sum(
      weights(fit, type = "prior") *
        residuals(fit, type = "response")^2
    ) /
      nobs(fit)
    expect_equal(pars$sigma2, expected_sigma2)
    expect_equal(
      mice:::d3.loglik(fit, pars),
      as.numeric(logLik(fit)),
      tolerance = 1e-8
    )
  }
})

test_that("D3 drops cases with zero weight, as case deletion does (#835)", {
  d <- data.frame(
    x = 1:8,
    y = c(2, 1, 4, 3, 7, 4, 9, 8),
    w = c(1, 2, 1, 2, 1, 0, 0, 0)
  )
  fit_lm <- function(data) lm(y ~ x, data = data, weights = w)
  fit_glm <- function(data) {
    glm(y ~ x, data = data, weights = w, family = gaussian)
  }
  for (fit in list(fit_lm, fit_glm)) {
    full <- fit(d)
    dropped <- fit(d[d$w > 0, ])
    pars <- mice:::d3.pars(full)
    expect_equal(pars$sigma2, mice:::d3.pars(dropped)$sigma2)
    expect_equal(mice:::d3.loglik(full, pars), as.numeric(logLik(dropped)))
    pars$beta <- pars$beta + c(0.2, -0.1)
    expect_equal(mice:::d3.loglik(full, pars), mice:::d3.loglik(dropped, pars))
  }

  imp <- mice(nhanes, m = 2, maxit = 1, seed = 1, printFlag = FALSE)
  w <- rep(c(1, 2, 0), length.out = 25)
  ok <- w > 0
  ref <- D3(
    with(imp, lm(chl ~ age + bmi, weights = w, subset = ok)),
    with(imp, lm(chl ~ age, weights = w, subset = ok))
  )$result
  z_lm <- D3(
    with(imp, lm(chl ~ age + bmi, weights = w)),
    with(imp, lm(chl ~ age, weights = w))
  )$result
  z_glm <- suppressWarnings(
    D3(
      with(imp, glm(chl ~ age + bmi, weights = w)),
      with(imp, glm(chl ~ age, weights = w))
    )$result
  )
  expect_true(all(is.finite(z_lm)))
  expect_equal(z_lm, ref)
  expect_equal(z_glm, ref)
})
