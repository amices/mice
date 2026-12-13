#########################
# TEST 1: Perfect Prediction / Complete Separation #
#########################
set.seed(123)

# Generate some dichotomous data
n <- 1e2
p <- 4
Sigma <- matrix(.7, nrow = p, ncol = p)
diag(Sigma) <- 1
x <- MASS::mvrnorm(n, rep(0, p), Sigma)

# Create Perfect Predictor
y <- factor(x[, 1] < 0, labels = c("y", "n"))

# Missing values
y[sample(1:n, n * .3)] <- NA
ry <- !is.na(y)
wy <- !ry

# Imputation well behaved
wellBehaved <- tryCatch(
  expr = {
    mice.impute.logreg(y = y, ry = ry, x = x[, -1])
  },
  error = function(e) {
    e
  },
  warning = function(w) {
    w
  }
)

# Imputation perfect prediction
perfectPred <- tryCatch(
  expr = {
    mice.impute.logreg(y = y, ry = ry, x = x)
  },
  error = function(e) {
    e
  },
  warning = function(w) {
    w
  }
)

# Test
test_that("MICE-IMPUTE-LOGREG-001: Complete separation results in same class as well behaved case", {
  expect_true(all.equal(class(wellBehaved), class(perfectPred)))
})

test_that("MICE-IMPUTE-LOGREG-002: augment() keeps the order of the levels", {
  aug <- function(y) {
    ry <- !is.na(y)
    x <- cbind(x = seq_along(y))
    mice:::augment(y, ry, x, !ry)$y
  }
  lev <- c("b", "c", "a")
  z <- factor(c("a", NA, "b", "c", "a", "b"), levels = lev)
  expect_identical(levels(aug(z)), lev)
  expect_identical(as.character(aug(z))[1:6], as.character(z))
  expect_identical(levels(aug(factor(z, levels = lev, ordered = TRUE))), lev)
  # without unobserved levels
  z <- factor(c("a", NA, "b", "a"), levels = lev)
  expect_identical(levels(aug(z)), c("b", "a"))
  # numeric
  expect_identical(aug(c(1, 0, NA))[1:3], c(1, 0, NA))
})

test_that("MICE-IMPUTE-LOGREG-003: the order of the levels does not matter", {
  set.seed(1)
  n <- 200
  v <- matrix(rnorm(n), dimnames = list(NULL, "v"))
  z <- ifelse(v[, 1] + rlogis(n) > 1, "yes", "no")
  z[1:50] <- NA
  prop <- function(levels) {
    f <- factor(z, levels = levels)
    mean(replicate(200, mean(mice.impute.logreg(f, !is.na(f), v) == "yes")))
  }
  expect_equal(prop(c("yes", "no")), prop(c("no", "yes")), tolerance = 0.1)
})
