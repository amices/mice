# Contribution: Mehmet Taha Eser / EserPsychometrics
# Candidate testthat port; archived executed assertions are preserved separately.
test_that("POOL-R-SQUARED-AUDIT: inverse preserves signs and ordered bounds", {
  x <- 1:10
  ys <- list(c(3,1,4,1,5,9,2,6,5,3), c(2,7,1,8,2,8,1,8,2,8),
             c(5,3,5,8,9,7,9,3,2,3))
  fits <- as.mira(lapply(ys, function(y) lm(y ~ x)))
  for (adjusted in c(FALSE, TRUE)) {
    v <- vapply(fits$analyses, function(f) {
      s <- summary(f)
      if (adjusted) s$adj.r.squared else s$r.squared
    }, numeric(1))
    root <- if (adjusted) sign(v) * sqrt(abs(v)) else sqrt(v)
    z <- atanh(root)
    total <- 1 / 7 + (1 + 1 / length(z)) * var(z)
    r <- tanh(mean(z) + c(0, -1, 1) * 1.96 * sqrt(total))
    expected <- if (adjusted) sign(r) * r^2 else pmax(r, 0)^2
    got <- as.numeric(pool.r.squared(fits, adjusted)[1, 1:3])
    expect_equal(got, expected, tolerance = 1e-12)
    expect_true(got[2] <= got[1] && got[1] <= got[3])
    expect_equal(as.numeric(pool.r.squared(pool(fits), adjusted)[1, 1:3]),
                 expected, tolerance = 1e-12)
  }
})
