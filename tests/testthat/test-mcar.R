test_that("mcar() counts all missing data patterns", {
  set.seed(1)
  d <- data.frame(a = rnorm(100), b = rnorm(100), c = rnorm(100))
  full <- d
  d$a[1:30] <- NA
  d$b[31:50] <- NA

  res <- mcar(d, imputed = list(full), method = "hawkins")
  # three patterns and the row of totals
  expect_identical(nrow(res$md.pattern), 4L)
  # Hawkins' chi-square has two degrees of freedom per pattern
  expect_identical(res$hawk_df, 6)
  expect_equal(res$hawk_p, pchisq(res$hawk_chisq, 6, lower.tail = FALSE))

  # two patterns are enough
  res <- mcar(d[-(31:50), ], imputed = list(full[-(31:50), ]))
  expect_identical(res$hawk_df, 4)

  # one removed pattern is kept as a row
  res <- mcar(d, imputed = list(full), min_n = 20)
  expect_identical(nrow(res$removed_patterns), 1L)
})

test_that("mcar() stops if there is only one missing data pattern", {
  d <- data.frame(a = c(1, 3, 2, 5, 4, 7), b = c(2, 1, 4, 3, 6, 5))
  expect_error(
    mcar(d, imputed = list(d, d)),
    "Two or more missing data patterns are required"
  )
})
