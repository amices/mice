impute <- function(data, ...) {
  mice(data, m = 2, maxit = 2, seed = 1, print = FALSE, ...)
}

test_that("METHOD-NIMP-001: a method for a complete variable is kept, not called (#602)", {
  meth <- make.method(nhanes, where = matrix(TRUE, nrow(nhanes), ncol(nhanes)))
  expect_identical(unname(meth["age"]), "pmm")
  imp <- impute(nhanes, method = meth)
  expect_identical(imp$method, meth)
  expect_identical(nrow(imp$imp$age), 0L)
  expect_identical(imp$imp, impute(nhanes)$imp)
})

test_that("METHOD-NIMP-002: a single method string is kept for complete variables", {
  imp <- impute(nhanes, method = "pmm")
  expect_identical(unname(imp$method), rep("pmm", 4L))
  expect_identical(imp$imp, impute(nhanes)$imp)
})

test_that("METHOD-NIMP-003: methods that fail without cells to impute are not called", {
  meth <- c(age = "polr", bmi = "pmm", hyp = "logreg", chl = "pmm")
  imp <- expect_silent(impute(nhanes2, method = meth))
  expect_identical(imp$method, meth)
  expect_identical(nrow(imp$imp$age), 0L)
  skip_if_not_installed("ranger")
  expect_silent(impute(nhanes2, method = "rf"))
})

test_that("METHOD-NIMP-004: an explicit empty method still skips an incomplete variable", {
  meth <- c(age = "", bmi = "", hyp = "pmm", chl = "pmm")
  imp <- impute(nhanes, method = meth)
  expect_identical(imp$method, meth)
  expect_true(all(is.na(imp$imp$bmi)))
  expect_identical(sum(is.na(complete(imp)$bmi)), sum(is.na(nhanes$bmi)))
})

test_that("METHOD-NIMP-005: a missing cluster outside where does not stop", {
  d <- brandsma[1:400, c("sch", "lpo", "iqv")]
  d$iqv[is.na(d$iqv)] <- mean(d$iqv, na.rm = TRUE)
  d$sch[1:5] <- NA
  pred <- make.predictorMatrix(d)
  pred[, ] <- 0
  pred["lpo", c("sch", "iqv")] <- c(-2, 1)
  where <- make.where(d)
  where[, "sch"] <- FALSE
  meth <- c(sch = "pmm", lpo = "2l.norm", iqv = "")
  imp <- suppressWarnings(
    impute(d, method = meth, predictorMatrix = pred, where = where)
  )
  expect_identical(imp$method, meth)
  expect_true(any(imp$loggedEvents$dep == "sch"))
  expect_error(
    impute(d, method = meth, predictorMatrix = pred),
    "cannot impute cluster membership"
  )
})

test_that("METHOD-NIMP-006: make.method() sets a method for complete variables", {
  expect_identical(
    make.method(nhanes),
    c(age = "pmm", bmi = "pmm", hyp = "pmm", chl = "pmm")
  )
  expect_identical(unname(make.method(nhanes2)["age"]), "polyreg")
  imp <- impute(nhanes2)
  expect_identical(unname(imp$method["age"]), "polyreg")
  expect_identical(nrow(imp$imp$age), 0L)
})

dtypes <- function() {
  set.seed(1)
  d <- nhanes
  d$id <- paste0("p", 1:25)
  d$date <- as.Date("2020-01-01") + round(10 * d$age + rnorm(25, 0, 3))
  d$time <- as.POSIXct("2020-01-01 08:00", tz = "UTC") + 60 * (1:25)
  d$dur <- as.difftime(5 * d$age + rnorm(25), units = "mins")
  d
}

test_that("METHOD-NIMP-007: character variables get the empty method", {
  d <- dtypes()
  meth <- make.method(d)
  expect_identical(unname(meth["id"]), "")
  expect_identical(unname(meth[c("date", "time", "dur")]), rep("pmm", 3L))
  pred <- suppressWarnings(make.predictorMatrix(d))
  pred[, "time"] <- 0
  imp <- suppressWarnings(impute(d, method = "pmm", predictorMatrix = pred))
  expect_identical(unname(imp$method["id"]), "")
})

test_that("METHOD-NIMP-008: an incomplete character variable is logged", {
  d <- nhanes
  d$id <- paste0("p", 1:25)
  d$id[3] <- NA
  imp <- suppressWarnings(impute(d))
  expect_true(is.na(complete(imp)$id[3]))
  le <- imp$loggedEvents
  expect_true(any(le$dep == "id" & grepl("cannot be imputed", le$out)))
  expect_true(any(le$meth == "character" & le$out == "id"))
})

test_that("METHOD-NIMP-009: date and time variables are imputed by pmm", {
  d <- dtypes()
  d$date[c(1, 4, 9)] <- NA
  d$time[c(2, 6)] <- NA
  d$dur[c(7, 8)] <- NA
  pred <- suppressWarnings(make.predictorMatrix(d))
  pred[, "time"] <- 0
  imp <- suppressWarnings(impute(d, predictorMatrix = pred))
  for (i in 1:2) {
    cd <- complete(imp, i)
    expect_s3_class(cd$date, "Date")
    expect_s3_class(cd$time, "POSIXct")
    expect_identical(attr(cd$time, "tzone"), "UTC")
    expect_s3_class(cd$dur, "difftime")
    expect_identical(units(cd$dur), "mins")
    expect_false(anyNA(cd[c("date", "time", "dur")]))
    expect_true(all(cd$date[c(1, 4, 9)] %in% d$date))
    expect_true(all(cd$time[c(2, 6)] %in% d$time))
  }
  expect_true(all(is.finite(imp$chainMean[c("date", "time", "dur"), , ])))
})

test_that("METHOD-NIMP-010: no type check for a method that is not called", {
  d <- nhanes
  d$sex <- factor(rep(c("m", "f"), length.out = 25))
  expect_no_warning(impute(d, method = "norm"))
  d$sex[2] <- NA
  expect_warning(impute(d, method = "norm"), "Type mismatch")
})
