context("nelsonaalen")

test_that("nelsonaalen() returns NA for missing time or status", {
  skip_if_not_installed("survival")
  d <- data.frame(time = c(5, 3, NA, 8, 2, 9), status = c(1, 1, 1, 0, NA, 1))
  complete <- complete.cases(d)
  result <- nelsonaalen(d, time, status)
  expect_length(result, nrow(d))
  expect_identical(is.na(result), !complete)
  expect_equal(result[complete], nelsonaalen(d[complete, ], time, status))
  no_timefix <- survival::coxph.control(timefix = FALSE)
  expect_equal(nelsonaalen(d, time, status, control = no_timefix), result)
})
