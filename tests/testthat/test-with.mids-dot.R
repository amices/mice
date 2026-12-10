nh <- nhanes
nh$hyp <- as.factor(nh$hyp)
imp <- mice(nh, m = 2, maxit = 2, seed = 1, print = FALSE)

test_that("WITH-DOT-001: glm with a dot formula (#265)", {
  fit <- with(imp, glm(hyp ~ ., family = binomial))
  ref <- with(imp, glm(hyp ~ age + bmi + chl, family = binomial))
  for (i in 1:2) {
    expect_equal(coef(fit$analyses[[i]]), coef(ref$analyses[[i]]))
  }
  expect_identical(fit$analyses[[1]]$call$data, as.name(".mice.data"))
  expect_s3_class(pool(fit), "mipo")
})

test_that("WITH-DOT-002: dot formulas work with D1() and D3()", {
  f1 <- with(imp, lm(bmi ~ .))
  f0 <- with(imp, lm(bmi ~ age))
  expect_s3_class(D1(f1, f0), "mice.anova")
  expect_s3_class(D3(f1, f0), "mice.anova")
})

test_that("WITH-DOT-003: namespaced calls and dot terms", {
  fit <- with(imp, stats::lm(bmi ~ . - chl))
  expect_identical(
    names(coef(fit$analyses[[1]])),
    c("(Intercept)", "age", "hyp2")
  )
})

test_that("WITH-DOT-004: calls without a dot formula are not changed", {
  fit <- with(imp, lm(bmi ~ age))
  expect_null(fit$analyses[[1]]$call$data)
  d <- complete(imp, 1)
  fit <- with(imp, lm(bmi ~ ., data = d))
  expect_identical(fit$analyses[[1]]$call$data, as.name("d"))
})

test_that("WITH-DOT-005: a formula stored in a variable", {
  f <- bmi ~ age + chl
  fit <- with(imp, lm(f))
  ref <- with(imp, lm(bmi ~ age + chl))
  for (i in 1:2) {
    expect_equal(coef(fit$analyses[[i]]), coef(ref$analyses[[i]]))
  }
  expect_identical(fit$analyses[[1]]$call$data, as.name(".mice.data"))
  expect_s3_class(pool(fit), "mipo")

  g <- hyp ~ bmi
  fit <- with(imp, glm(formula = g, family = binomial))
  ref <- with(imp, glm(hyp ~ bmi, family = binomial))
  expect_equal(coef(fit$analyses[[2]]), coef(ref$analyses[[2]]))
})

test_that("WITH-DOT-006: stored dot formulas, local formulas and D1()", {
  f <- bmi ~ .
  fit <- with(imp, lm(f))
  ref <- with(imp, lm(bmi ~ .))
  expect_equal(coef(fit$analyses[[1]]), coef(ref$analyses[[1]]))

  fit.local <- function(imp) {
    f1 <- bmi ~ age + chl
    f0 <- bmi ~ age
    D1(with(imp, lm(f1)), with(imp, lm(f0)))
  }
  expect_s3_class(fit.local(imp), "mice.anova")
})

test_that("WITH-DOT-007: only variables holding a formula count", {
  env <- new.env()
  assign("f", bmi ~ age, envir = env)
  assign("bmi", bmi ~ age, envir = env)
  assign("x", 1:3, envir = env)
  vn <- names(nh)
  expect_true(needs.data.arg(quote(lm(f)), env, vn))
  # a column of the data is not a stored formula
  expect_false(needs.data.arg(quote(lm(bmi)), env, vn))
  expect_false(needs.data.arg(quote(lm(x)), env, vn))
  expect_false(needs.data.arg(quote(lm(nothere)), env, vn))
  expect_false(needs.data.arg(quote(lm(f, data = d)), env, vn))
  expect_false(needs.data.arg(quote(mean(f)), env, vn))
})
