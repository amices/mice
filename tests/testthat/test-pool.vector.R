test_that("POOL-VECTOR-001: pool(fit)$pooled and pool.vector(summary(fit)) are identical", {
  # conventional flow
  imp <- mice(nhanes2, m = 2, maxit = 2, seed = 1, print = FALSE)
  fit <- with(imp, lm(chl ~ age + bmi + hyp))
  est1 <- pool(fit)$pooled

  # using pool.vector on tidy parameters
  par <- summary(fit)[, c("term", "estimate", "std.error", "df.residual")]
  est2 <- pool.vector(par)

  expect_identical(est1, est2)
})

# Two terms with different complete-data df (#833)
w_df <- data.frame(
  term = rep(c("a", "b"), 3),
  estimate = c(1, 2, 1.2, 2.5, .9, 1.6),
  std.error = c(.3, .4, .3, .5, .35, .45),
  df.residual = rep(c(8, 200), 3)
)

test_that("POOL-VECTOR-002: df.residual is used per term, in any row order", {
  reference <- do.call(
    rbind,
    lapply(split(w_df, w_df$term), function(d) {
      m <- nrow(d)
      q <- mean(d$estimate)
      b <- var(d$estimate)
      total <- mean(d$std.error^2) + (1 + 1 / m) * b
      lambda <- (1 + 1 / m) * b / total
      old <- (m - 1) / lambda^2
      nu <- d$df.residual[1]
      obs <- (nu + 1) / (nu + 3) * nu * (1 - lambda)
      df <- old * obs / (old + obs)
      data.frame(
        df = df,
        p.value = 2 * pt(abs(q / sqrt(total)), df, lower.tail = FALSE),
        conf.low = q - qt(.975, df) * sqrt(total),
        conf.high = q + qt(.975, df) * sqrt(total)
      )
    })
  )
  a <- pool.table(w_df)
  b <- pool.table(w_df[c(2, 1, 4, 3, 6, 5), ])
  b <- b[match(as.character(a$term), as.character(b$term)), ]
  expect_equal(a$dfcom, c(8, 200))
  for (column in names(reference)) {
    expect_equal(a[[column]], reference[[column]], tolerance = 1e-10)
    expect_equal(a[[column]], b[[column]], tolerance = 1e-12)
  }
})

test_that("POOL-VECTOR-003: df.residual takes precedence over dfcom", {
  w <- data.frame(
    term = rep("a", 3),
    estimate = c(1, 1.2, .9),
    std.error = c(.3, .3, .35)
  )
  fallback <- pool.table(w, dfcom = 8)
  w$df.residual <- rep(8, 3)
  explicit <- pool.table(w, dfcom = 200)

  m <- nrow(w)
  total <- mean(w$std.error^2) + (1 + 1 / m) * var(w$estimate)
  lambda <- (1 + 1 / m) * var(w$estimate) / total
  old <- (m - 1) / lambda^2
  obs <- (8 + 1) / (8 + 3) * 8 * (1 - lambda)

  expect_equal(fallback, explicit, tolerance = 1e-12)
  expect_equal(fallback$dfcom, 8)
  expect_equal(fallback$df, old * obs / (old + obs), tolerance = 1e-12)
})

test_that("POOL-VECTOR-004: reiter2003 keeps term-specific dfcom", {
  result <- pool.table(w_df, rule = "reiter2003")
  expected <- do.call(
    rbind,
    lapply(split(w_df, w_df$term), function(d) {
      m <- nrow(d)
      ubar <- mean(d$std.error^2)
      b <- var(d$estimate)
      c(total = ubar + b / m, df = (m - 1) * (1 + m * ubar / b)^2)
    })
  )
  expect_equal(result$t, unname(expected[, "total"]), tolerance = 1e-12)
  expect_equal(result$df, unname(expected[, "df"]), tolerance = 1e-12)
  expect_equal(result$dfcom, c(8, 200))
  expect_true(all(is.na(result$lambda)))
  expect_true(all(is.na(result$fmi)))
})

test_that("POOL-VECTOR-005: df.residual varying within a term is an error", {
  w <- w_df
  w$df.residual[5] <- 9
  for (rule in c("rubin1987", "reiter2003")) {
    expect_error(
      pool.table(w, rule = rule),
      "varies for: a$"
    )
  }
  w <- w_df[w_df$term == "a", c("estimate", "std.error", "df.residual")]
  w$df.residual[2] <- 9
  expect_error(
    suppressWarnings(pool.vector(w)),
    "must be constant within each parameter"
  )
})
