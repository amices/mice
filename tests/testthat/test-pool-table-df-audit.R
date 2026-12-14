# Contribution: Mehmet Taha Eser / EserPsychometrics
# Candidate port; constant complete-data df WITHIN each term is intentional.
test_that("POOL-VECTOR-AUDIT: term-specific df and inference are order invariant", {
  w <- data.frame(term = rep(c("a", "b"), 3),
    estimate = c(1, 2, 1.2, 2.5, .9, 1.6),
    std.error = c(.3, .4, .3, .5, .35, .45),
    df.residual = rep(c(8, 200), 3))
  reference <- do.call(rbind, lapply(split(w, w$term), function(d) {
    m <- nrow(d)
    q <- mean(d$estimate)
    b <- var(d$estimate)
    total <- mean(d$std.error^2) + (1 + 1 / m) * b
    lambda <- (1 + 1 / m) * b / total
    old <- (m - 1) / lambda^2
    nu <- d$df.residual[1]
    obs <- (nu + 1) / (nu + 3) * nu * (1 - lambda)
    df <- old * obs / (old + obs)
    data.frame(df = df, p.value = 2 * pt(abs(q / sqrt(total)), df,
      lower.tail = FALSE), conf.low = q - qt(.975, df) * sqrt(total),
      conf.high = q + qt(.975, df) * sqrt(total))
  }))
  a <- pool.table(w)
  b <- pool.table(w[c(2, 1, 4, 3, 6, 5), ])
  b <- b[match(as.character(a$term), as.character(b$term)), ]
  for (column in names(reference)) {
    expect_equal(a[[column]], reference[[column]], tolerance = 1e-10)
    expect_equal(a[[column]], b[[column]], tolerance = 1e-12)
  }
})

test_that("POOL-VECTOR-AUDIT: finite dfcom fallback matches explicit row df", {
  w <- data.frame(term = rep("a", 3), estimate = c(1, 1.2, .9),
                  std.error = c(.3, .3, .35))
  fallback <- pool.table(w, dfcom = 8)
  w$df.residual <- rep(8, 3)
  explicit <- pool.table(w, dfcom = 200)

  m <- nrow(w)
  ubar <- mean(w$std.error^2)
  between <- var(w$estimate)
  total <- ubar + (1 + 1 / m) * between
  lambda <- (1 + 1 / m) * between / total
  old <- (m - 1) / lambda^2
  observed <- (8 + 1) / (8 + 3) * 8 * (1 - lambda)
  expected_df <- old * observed / (old + observed)

  expect_equal(fallback, explicit, tolerance = 1e-12)
  expect_equal(fallback$dfcom, 8)
  expect_equal(fallback$t, total, tolerance = 1e-12)
  expect_equal(fallback$df, expected_df, tolerance = 1e-12)
})

test_that("POOL-VECTOR-AUDIT: valid Reiter pooling retains term-specific df", {
  w <- data.frame(term = rep(c("a", "b"), 3),
                  estimate = c(1, 2, 1.2, 2.5, .9, 1.6),
                  std.error = c(.3, .4, .3, .5, .35, .45),
                  df.residual = rep(c(8, 200), 3))
  reference <- lapply(split(w, w$term), function(d) {
    m <- nrow(d)
    ubar <- mean(d$std.error^2)
    between <- var(d$estimate)
    c(total = ubar + between / m,
      df = (m - 1) * (1 + m * ubar / between)^2)
  })
  expected <- do.call(rbind, reference)
  result <- pool.table(w, rule = "reiter2003")

  expect_equal(result$t, unname(expected[, "total"]), tolerance = 1e-12)
  expect_equal(result$df, unname(expected[, "df"]), tolerance = 1e-12)
  expect_equal(result$dfcom, c(8, 200))
  expect_true(all(is.na(result$lambda)))
  expect_true(all(is.na(result$fmi)))
})

# Scope guard: do not invent a pooling rule when df differ within a term.
test_that("POOL-VECTOR-AUDIT: varying within-term df require an explicit policy", {
  w <- data.frame(term = rep("a", 3), estimate = c(1, 1.2, .9),
                  std.error = c(.3, .3, .35), df.residual = c(8, 9, 8))
  for (rule in c("rubin1987", "reiter2003")) {
    expect_error(pool.table(w, rule = rule),
                 "Complete-data df must be constant within each pooled term")
  }
})
