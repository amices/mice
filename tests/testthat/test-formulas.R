data <- nhanes

test_that("FORMULAS-001: model.matrix() deletes incomplete cases", {
  expect_identical(dim(model.matrix(~age, data)), c(25L, 2L))
  expect_identical(dim(model.matrix(~chl, data)), c(15L, 2L))
  expect_identical(dim(model.matrix(~ poly(age), data)), c(25L, 2L))
  expect_error(
    model.matrix(~ poly(chl), data),
    "missing values are not allowed in 'poly'"
  )
  expect_identical(dim(model.matrix(~ poly(chl, raw = TRUE), data)), c(15L, 2L))
})

test_that("FORMULAS-002: mice() accepts poly() in a formula", {
  form <- list(bmi ~ poly(chl, 2) + age + hyp)
  pred <- make.predictorMatrix(nhanes)
  expect_silent(mice(
    data,
    form = form,
    pred = pred,
    m = 1,
    maxit = 2,
    print = FALSE
  ))
})

impute.bmi <- function(formula, data = nhanes2) {
  imp <- mice(
    data,
    formulas = list(bmi = formula, hyp = hyp ~ age, chl = chl ~ age),
    m = 1,
    maxit = 2,
    seed = 1,
    print = FALSE
  )
  complete(imp)
}

test_that("FORMULAS-003: the dot is expanded inside a formula", {
  expand <- function(formula, data = nhanes) {
    f <- mice:::mice.expand.dots(formula, data)
    paste(deparse(f), collapse = "")
  }
  expect_identical(expand(bmi ~ .), "bmi ~ age + hyp + chl")
  expect_identical(expand(bmi + hyp ~ .), "bmi + hyp ~ age + chl")
  expect_identical(expand(bmi ~ . - hyp), "bmi ~ age + chl")
  expect_identical(expand(bmi ~ . - hyp - age - chl), "bmi ~ 1")
  expect_identical(
    expand(bmi ~ .^2),
    "bmi ~ age + hyp + chl + age:hyp + age:chl + hyp:chl"
  )
  expect_identical(
    expand(bmi ~ (. - hyp) * hyp + log(chl)),
    "bmi ~ age + chl + hyp + log(chl) + age:hyp + hyp:chl"
  )
  expect_identical(
    expand(bmi ~ . + I(chl^2)),
    "bmi ~ age + hyp + chl + I(chl^2)"
  )
  expect_error(expand(bmi ~ log(.)), "inside a function")

  # no dot, one column, names with a space
  expect_identical(expand(bmi ~ 0 + chl), "bmi ~ 0 + chl")
  expect_identical(expand(bmi ~ ., nhanes["bmi"]), "bmi ~ 1")
  data <- setNames(nhanes[1:3], c("age", "bmi", "body mass"))
  expect_identical(expand(bmi ~ ., data), "bmi ~ age + `body mass`")

  # the functions of the user can be found
  f <- bmi ~ . + chl
  environment(f) <- new.env()
  expect_identical(
    environment(mice:::mice.expand.dots(f, nhanes)),
    environment(f)
  )
})

test_that("FORMULAS-004: mice() imputes by formulas with a dot", {
  expect_identical(impute.bmi(bmi ~ . - hyp), impute.bmi(bmi ~ age + chl))
  expect_false(identical(impute.bmi(bmi ~ . - hyp), impute.bmi(bmi ~ .)))
  expect_identical(
    suppressWarnings(impute.bmi(bmi ~ (. - hyp)^2)),
    suppressWarnings(impute.bmi(bmi ~ age * chl))
  )
})

test_that("FORMULAS-005: the intercept is always included", {
  expect_identical(impute.bmi(bmi ~ 0 + chl), impute.bmi(bmi ~ chl))
  expect_identical(impute.bmi(bmi ~ chl + age - 1), impute.bmi(bmi ~ chl + age))
  expect_identical(impute.bmi(bmi ~ 0 + age), impute.bmi(bmi ~ age))
  expect_identical(impute.bmi(bmi ~ 0), impute.bmi(bmi ~ 1))
})

test_that("FORMULAS-006: dots with blocks, and names with a space", {
  imp <- mice(
    nhanes,
    blocks = list(bmi = "bmi", hyp = "hyp", chl = "chl"),
    formulas = list(bmi = bmi ~ ., hyp = hyp ~ ., chl = chl ~ .),
    m = 1,
    maxit = 1,
    print = FALSE
  )
  expect_false(anyNA(complete(imp)))

  data <- nhanes
  names(data)[2] <- "body mass"
  imp <- mice(
    data,
    formulas = list(hyp ~ ., `body mass` ~ ., chl ~ 1),
    m = 1,
    maxit = 1,
    print = FALSE
  )
  expect_false(anyNA(complete(imp)))
})
