# Contribution: Mehmet Taha Eser / EserPsychometrics
# Positive-weight case deletion is the oracle, including for Gaussian glm.
# The original port and its invalid logLik.glm(full) assertion are preserved.
test_that("D3-AUDIT: Gaussian zero weights agree with case deletion", {
  d <- data.frame(x = 1:8, y = c(2, 1, 4, 3, 7, 4, 9, 8),
                  w = c(1, 2, 1, 2, 1, 0, 0, 0))
  for (kind in c("lm", "glm")) {
    fit <- function(data) {
      if (kind == "lm") lm(y ~ x, data = data, weights = w)
      else glm(y ~ x, data = data, weights = w, family = gaussian)
    }
    full <- fit(d)
    dropped <- fit(d[d$w > 0, ])
    pars <- mice:::d3.pars(full)
    expect_equal(pars$sigma2, mice:::d3.pars(dropped)$sigma2,
                 tolerance = 1e-12)
    ll <- mice:::d3.loglik(full, pars)
    expect_true(is.finite(ll))
    expect_equal(ll, as.numeric(logLik(dropped)), tolerance = 1e-10)
    pars$beta <- pars$beta + c(.2, -.1)
    expect_equal(mice:::d3.loglik(full, pars),
                 mice:::d3.loglik(dropped, pars), tolerance = 1e-10)
  }
})
