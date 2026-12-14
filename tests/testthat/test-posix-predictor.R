posix.data <- function() {
  d <- nhanes
  d$time <- as.POSIXct("2020-01-01 08:00", tz = "UTC") + 60 * (1:25)
  d
}

test_that("POSIX-001: a POSIXct predictor that varies by minutes works (#817)", {
  d <- posix.data()
  for (meth in c("pmm", "norm")) {
    imp <- expect_silent(
      mice(d, method = meth, m = 2, maxit = 2, seed = 1, print = FALSE)
    )
    expect_false(anyNA(complete(imp)[c("bmi", "hyp", "chl")]))
    expect_identical(complete(imp)$time, d$time)
  }
})

test_that("POSIX-002: a POSIXct predictor works with the formula calltype", {
  d <- posix.data()
  imp <- mice(
    d,
    formulas = list(
      bmi = bmi ~ age + time,
      hyp = hyp ~ age + time,
      chl = chl ~ age + time
    ),
    m = 1,
    maxit = 2,
    seed = 1,
    print = FALSE
  )
  expect_false(anyNA(complete(imp)[c("bmi", "hyp", "chl")]))
})

test_that("POSIX-003: centering shifts only the POSIXct columns", {
  d <- posix.data()
  d$date <- as.Date("2020-01-01") + 1:25
  x <- obtain.design(d)
  expect_equal(mean(x[, "time"]), 0)
  expect_equal(unname(x[, "time"]), 60 * (1:25) - mean(60 * (1:25)))
  expect_equal(unname(x[, "date"]), as.numeric(d$date))
  expect_equal(unname(x[, "chl"]), d$chl)
})

test_that("POSIX-004: a POSIXlt column is centered too", {
  d <- data.frame(y = c(1, NA, 3, 4))
  d$t <- as.POSIXlt("2020-01-01 08:00", tz = "UTC") + 60 * (1:4)
  x <- obtain.design(d)
  expect_equal(unname(x[, "t"]), c(-90, -30, 30, 90))
})
