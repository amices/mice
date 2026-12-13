skip_if_not_installed("MASS")

methods <- c("polyreg", "polr", "lda", "cart")

impute <- function(method, y, ry, x, ...) {
  if (method == "polr") {
    y <- as.ordered(y)
  }
  f <- get(paste0("mice.impute.", method), envir = asNamespace("mice"))
  f(y, ry, x, ...)
}

set.seed(1)
n <- 60
x <- cbind(x1 = rnorm(n), x2 = rnorm(n))
y <- cut(x[, 1] + rlogis(n), c(-Inf, -1, 1, Inf), labels = c("a", "b", "c"))
ry <- rep(c(TRUE, FALSE), c(40, 20))

test_that("BOOTSTRAP-DRAWS-001: bootstrap adds variation between imputations", {
  skip_on_cran()
  # number of cases imputed as "a", with many cases at the same x
  x1 <- rbind(x[ry, ], matrix(0, 2000, 2))
  y1 <- factor(c(as.character(y[ry]), rep(NA, 2000)))
  for (method in methods) {
    sds <- vapply(
      c(TRUE, FALSE),
      function(b) {
        set.seed(1)
        sd(replicate(
          25,
          mean(impute(method, y1, !is.na(y1), x1, bootstrap = b) == "a")
        ))
      },
      numeric(1)
    )
    expect_gt(sds[1], 3 * sds[2])
  }
})

test_that("BOOTSTRAP-DRAWS-002: augmented records are not resampled", {
  wy <- !ry
  aug <- mice:::augment(y, ry, x, wy)
  set.seed(1)
  boot <- mice:::bootstrap.augmented(aug, ry)
  extra <- seq_along(aug$w) > n
  expect_identical(boot$w[extra], aug$w[extra])
  expect_identical(boot$w[wy], aug$w[wy])
  expect_equal(sum(boot$w[which(ry)]), sum(ry))
  expect_true(any(boot$w[which(ry)] == 0))
  expect_identical(boot[c("y", "ry", "x", "wy")], aug[c("y", "ry", "x", "wy")])
})

test_that("BOOTSTRAP-DRAWS-003: categories remain without predictors", {
  y1 <- factor(c(rep("a", 30), rep("b", 29), "c"))
  ry1 <- rep(TRUE, 60)
  x0 <- x[, 0]
  aug <- mice:::bootstrap.augmented(
    mice:::augment(y1, ry1, x0, !ry1),
    ry1
  )
  expect_true(all(table(aug$y[aug$ry & aug$w > 0]) > 0))
  expect_equal(sum(aug$w), 61)
  y1[1:5] <- NA
  for (method in c("polyreg", "polr")) {
    imp <- impute(method, y1, !is.na(y1), x0)
    expect_length(imp, 5)
    expect_true(all(imp %in% levels(y1)))
  }
})

test_that("BOOTSTRAP-DRAWS-004: one missing value does not swap categories", {
  y1 <- factor(c(NA, rep("no", 55), rep("yes", 4)))
  for (method in methods) {
    for (b in c(TRUE, FALSE)) {
      set.seed(1)
      imp <- replicate(
        20,
        impute(method, y1, !is.na(y1), 0.01 * x, bootstrap = b)
      )
      expect_gt(sum(imp == "no"), 12)
    }
  }
})

test_that("BOOTSTRAP-DRAWS-005: categories without observations are not imputed", {
  y1 <- factor(y, levels = c("a", "empty", "b", "c"))
  for (method in methods) {
    for (b in c(TRUE, FALSE)) {
      set.seed(1)
      imp <- suppressWarnings(
        replicate(10, impute(method, y1, ry, x, bootstrap = b))
      )
      expect_false("empty" %in% imp)
      expect_setequal(unique(c(imp)), c("a", "b", "c"))
    }
  }
})

test_that("BOOTSTRAP-DRAWS-006: one missing value is augmented", {
  ry1 <- c(FALSE, rep(TRUE, n - 1))
  aug <- mice:::augment(y, ry1, x, !ry1)
  expect_length(aug$w, n + 2 * 2 * 3)
})

test_that("BOOTSTRAP-DRAWS-007: cart bootstraps numeric outcomes", {
  z <- x[, 1] + x[, 2]
  imp <- mice.impute.cart(z, ry, x)
  expect_length(imp, sum(!ry))
  expect_true(all(imp %in% z[ry]))
})

test_that("BOOTSTRAP-DRAWS-008: blots switches off the bootstrap", {
  dat <- data.frame(x, y = y)
  dat$y[!ry] <- NA
  fit <- function(...) {
    mice(dat, m = 2, maxit = 1, print = FALSE, seed = 1, ...)$imp$y
  }
  expect_identical(
    fit(blots = list(y = list(bootstrap = TRUE))),
    fit()
  )
  expect_false(identical(
    fit(blots = list(y = list(bootstrap = FALSE))),
    fit()
  ))
})
