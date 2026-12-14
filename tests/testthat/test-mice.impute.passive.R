context("mice.impute.passive")

# Adds column ratio by passive imputation
impute.ratio <- function(value, method = "~ I(chl / bmi)", ...) {
  data <- nhanes
  data$ratio <- value
  meth <- make.method(data)
  meth["ratio"] <- method
  pred <- make.predictorMatrix(data)
  pred[, "ratio"] <- 0
  mice(
    data,
    method = meth,
    predictorMatrix = pred,
    m = 2,
    maxit = 2,
    seed = 1,
    print = FALSE,
    ...
  )
}

test_that("MICE-IMPUTE-PASSIVE-001: a new column with only NA gets the calculated values", {
  imp <- impute.ratio(NA)
  cmp <- complete(imp, "long")
  expect_equal(as.numeric(cmp$ratio), cmp$chl / cmp$bmi)
  expect_identical(
    complete(imp, "all"),
    complete(impute.ratio(NA_real_), "all")
  )

  # in a later call
  cmp <- complete(mice.mids(imp, print = FALSE))
  expect_equal(as.numeric(cmp$ratio), cmp$chl / cmp$bmi)
})

test_that("MICE-IMPUTE-PASSIVE-002: other logical columns do not change", {
  # with observed values
  imp <- impute.ratio(rep(c(TRUE, NA), length.out = 25), "~ I(chl > 200)")
  cmp <- complete(imp)
  expect_true(is.logical(cmp$ratio))
  mis <- is.na(imp$data$ratio)
  expect_identical(cmp$ratio[mis], (cmp$chl > 200)[mis])

  # without a passive method
  expect_true(is.logical(impute.ratio(NA, "")$data$ratio))
})

test_that("MICE-IMPUTE-PASSIVE-003: a new column gets the type of the calculated values", {
  cmp <- complete(impute.ratio(NA, "~ I(chl > 200)"), "long")
  expect_identical(as.vector(cmp$ratio), cmp$chl > 200)
  expect_true(is.logical(cmp$ratio))

  cmp <- complete(impute.ratio(NA, "~ as.character(chl)"), "long")
  expect_identical(as.vector(cmp$ratio), as.character(cmp$chl))
})
