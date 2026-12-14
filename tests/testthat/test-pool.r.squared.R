data(nhanes)
imp <- mice::mice(nhanes, maxit = 2, m = 2, seed = 10, print = FALSE)
fit_mira <- with(data = imp, exp = lm(chl ~ age + bmi))
fit_mipo <- mice::pool(fit_mira)

test_that("POOL-R-SQUARED-001: pool.r.squared mira", {
  result <- as.vector(pool.r.squared(fit_mira, adjusted = FALSE)[1, ])
  expect_equal(length(result), 4L)
})

test_that("POOL-R-SQUARED-002: r.squared mipo", {
  result <- as.vector(pool.r.squared(fit_mipo, adjusted = FALSE)[1, ])
  expect_equal(length(result), 4L)
})

test_that("POOL-R-SQUARED-003: back-transformation keeps sign and order of limits", {
  x <- 1:10
  ys <- list(
    c(3, 1, 4, 1, 5, 9, 2, 6, 5, 3),
    c(2, 7, 1, 8, 2, 8, 1, 8, 2, 8),
    c(5, 3, 5, 8, 9, 7, 9, 3, 2, 3)
  )
  fits <- as.mira(lapply(ys, function(y) lm(y ~ x)))
  for (adjusted in c(FALSE, TRUE)) {
    v <- vapply(
      fits$analyses,
      function(f) {
        s <- summary(f)
        if (adjusted) s$adj.r.squared else s$r.squared
      },
      numeric(1)
    )
    root <- if (adjusted) sign(v) * sqrt(abs(v)) else sqrt(v)
    z <- atanh(root)
    total <- 1 / 7 + (1 + 1 / length(z)) * var(z)
    r <- tanh(mean(z) + c(0, -1, 1) * 1.96 * sqrt(total))
    expected <- if (adjusted) sign(r) * r^2 else pmax(r, 0)^2
    got <- as.numeric(pool.r.squared(fits, adjusted)[1, 1:3])
    expect_equal(got, expected, tolerance = 1e-12)
    expect_true(got[2] <= got[1] && got[1] <= got[3])
    expect_equal(
      as.numeric(pool.r.squared(pool(fits), adjusted)[1, 1:3]),
      expected,
      tolerance = 1e-12
    )
  }
})
