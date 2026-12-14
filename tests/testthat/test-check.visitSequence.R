data <- mice::nhanes

test_that("CHECK-VISITSEQUENCE-001: mice() takes numerical and character visitSequence", {
  expect_silent(imp <- mice(data, visitSequence = 4:1, m = 1, print = FALSE))
  expect_silent(
    imp <- mice(data, visitSequence = rev(names(data)), m = 1, print = FALSE)
  )
})

test_that("CHECK-VISITSEQUENCE-002: Passive variable is moved to end of visitSequence when not user-defined", {
  data <- data.frame(
    p = rep(NA_real_, 8),
    x = c(1, NA, 3, 4, NA, 3, 2, NA),
    y = c(2, 3, NA, 5, 6, 3, 4, NA)
  )

  # Problem case: p = y * x. Updated before x and y are imputed
  set.seed(1)
  ini <- mice(data, maxit = 0, remove.constant = FALSE)
  meth <- ini$method
  meth["p"] <- "~ I(y * x)"

  imp1 <- mice(data, method = meth, maxit = 1, print = FALSE)
  expect_setequal(imp1$visitSequence, c("x", "y", "p"))
})

df <- mice::boys[, c(2, 3, 6)]
meth <- mice::make.method(df)
mods <- list(
  hgt ~ wgt + gen,
  gen ~ hgt + wgt,
  wgt ~ hgt + gen
)
test_that("CHECK-VISITSEQUENCE-003: method and formulas can have different orders", {
  expect_silent(
    imp <- mice::mice(
      df,
      method = meth,
      formulas = mods,
      m = 1,
      maxit = 1,
      print = FALSE
    )
  )
})

test_that("CHECK-VISITSEQUENCE-004: all keywords keep complete blocks (#818)", {
  vs <- function(v) mice(data, maxit = 0, visitSequence = v)$visitSequence
  expect_identical(vs(NULL), c("age", "bmi", "hyp", "chl"))
  expect_identical(vs("roman"), vs(NULL))
  expect_identical(vs("arabic"), c("chl", "hyp", "bmi", "age"))
  expect_identical(vs("monotone"), c("age", "hyp", "bmi", "chl"))
  expect_identical(vs("revmonotone"), c("chl", "bmi", "hyp", "age"))
  expect_identical(vs("mono"), vs("monotone"))
})

test_that("CHECK-VISITSEQUENCE-005: a single block name is not a keyword (#818)", {
  expect_identical(
    mice(data, maxit = 0, visitSequence = "bmi")$visitSequence,
    "bmi"
  )
  expect_error(
    mice(data, maxit = 0, visitSequence = "nonsense"),
    "should be one of"
  )
})

test_that("CHECK-VISITSEQUENCE-006: \"roman\" gives the same imputations as NULL", {
  imp1 <- mice(data, m = 2, maxit = 2, seed = 1, print = FALSE)
  imp2 <- mice(
    data,
    m = 2,
    maxit = 2,
    seed = 1,
    print = FALSE,
    visitSequence = "roman"
  )
  expect_identical(imp1$imp, imp2$imp)
})
