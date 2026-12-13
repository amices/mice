test_that("MICE-IMPUTE-POLR-001: polr for only gen works", {
  imp1 <- mice(boys, blocks = list("gen"), print = FALSE, m = 1, maxit = 1)
  expect_true(is.mids(imp1))
})

test_that("MICE-IMPUTE-POLR-002: polr uses the order of an unordered factor", {
  set.seed(1)
  n <- 400
  lev <- c("low", "mid", "high")
  v <- rnorm(n)
  z <- cut(4 * v + rlogis(n), c(-Inf, -2, 2, Inf), labels = lev)
  z <- factor(as.character(z), levels = lev)
  z[1:100] <- NA
  w <- mice.impute.polr(z, !is.na(z), cbind(v = v))
  w <- as.integer(factor(w, levels = lev))
  # alphabetical order would make the relation with v not monotone
  expect_gt(cor(w, v[1:100], method = "spearman"), 0.7)
  expect_true(all(w[v[1:100] < -1.5] == 1))
  expect_true(all(w[v[1:100] > 1.5] == 3))
})
