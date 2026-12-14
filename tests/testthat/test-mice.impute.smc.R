skip_if_not_installed("smcfcs")
skip_if_not(
  exists("smcfcs.cycle", envir = asNamespace("smcfcs"), inherits = FALSE),
  "smcfcs has no smcfcs.cycle()"
)
skip_if_not_installed("survival")

# mice() with an smc block holding the variables in smc, the substantive
# model sm and further blots for the block in ...
run.smc <- function(
  data,
  smc,
  sm,
  ...,
  m = 5,
  maxit = 5,
  seed = 1,
  other = "pmm"
) {
  rest <- setdiff(names(data), smc)
  blocks <- make.blocks(c(list(smc = smc), as.list(rest)))
  meth <- make.method(data, blocks = blocks)
  meth[rest][meth[rest] != ""] <- other
  meth["smc"] <- "smc"
  suppressWarnings(mice(
    data,
    blocks = blocks,
    method = meth,
    formulas = list(smc = sm),
    blots = list(smc = list(...)),
    m = m,
    maxit = maxit,
    seed = seed,
    print = FALSE
  ))
}

# pooled estimates of fit, named by term
est <- function(fit) {
  s <- summary(pool(fit))
  stats::setNames(s$estimate, as.character(s$term))
}

# expects the pooled estimates of model, fitted to imp, within tol of the
# estimates of model fitted to the complete data, attribute "full" of data
expect_recovers <- function(imp, data, model, tol = 0.1) {
  b <- est(with(imp, eval(model)))
  full <- coef(eval(model, attr(data, "full")))
  expect_equal(names(b), names(full))
  expect_lt(max(abs(b - full)), tol)
}

# data with attribute "full", the data before x and the variables in
# also were made missing at random by probability p
ampute.mar <- function(full, p, vars = "x") {
  data <- full
  for (v in vars) {
    data[[v]][runif(nrow(data)) < p] <- NA
  }
  attr(data, "full") <- full
  data
}

# completed data, as the method gets them, and r, where, ignore
smc.args <- function(data) {
  r <- !is.na(data)
  cmp <- data
  for (j in names(data)) {
    cmp[[j]][!r[, j]] <- cmp[[j]][r[, j]][1L]
  }
  list(data = cmp, r = r, where = !r, ignore = rep(FALSE, nrow(data)))
}

inputs <- function(data, formula, block, ...) {
  a <- smc.args(data)
  smc.inputs(
    data = a$data,
    formula = formula,
    r = a$r,
    where = a$where,
    ignore = a$ignore,
    block = block,
    ...
  )
}

# simulated data: covariate x missing at random depending on the outcome
sim.lm <- function(n) {
  z <- rnorm(n)
  x <- 0.5 * z + rnorm(n)
  y <- 1 + x + 0.5 * x^2 + 0.5 * z + rnorm(n)
  full <- data.frame(y = y, z = z, x = x)
  ampute.mar(full, plogis(-1 + 0.5 * (y - mean(y))))
}

test_that("MICE-IMPUTE-SMC-001: lm with a quadratic term", {
  skip_on_cran()
  set.seed(11)
  dat <- sim.lm(2000)
  imp <- run.smc(dat, "x", y ~ x + I(x^2) + z, smtype = "lm")
  expect_recovers(imp, dat, quote(lm(y ~ x + I(x^2) + z)))
})

test_that("MICE-IMPUTE-SMC-002: lm with an incomplete outcome", {
  skip_on_cran()
  set.seed(12)
  dat <- sim.lm(2000)
  dat$y[sample(2000, 300)] <- NA
  imp <- run.smc(dat, c("y", "x"), y ~ x + I(x^2) + z, smtype = "lm")
  expect_false(anyNA(complete(imp)))
  expect_recovers(imp, dat, quote(lm(y ~ x + I(x^2) + z)))
})

sim.logistic <- function(n) {
  z <- rnorm(n)
  x <- 0.5 * z + rnorm(n)
  x2 <- rbinom(n, 1, plogis(0.5 * z))
  y <- rbinom(n, 1, plogis(-0.5 + x + x2 - 0.5 * z))
  full <- data.frame(y = y, z = z, x = x, x2 = x2)
  ampute.mar(full, plogis(-1.5 + 1.5 * y), c("x", "x2"))
}

test_that("MICE-IMPUTE-SMC-003: logistic, binary covariate by default", {
  skip_on_cran()
  set.seed(13)
  dat <- sim.logistic(3000)
  expect_identical(
    inputs(dat, y ~ x + x2 + z, c("x", "x2"), smtype = "logistic")$method,
    c("", "", "norm", "logreg")
  )
  imp <- run.smc(dat, c("x", "x2"), y ~ x + x2 + z, smtype = "logistic")
  expect_recovers(imp, dat, quote(glm(y ~ x + x2 + z, family = binomial)))
})

test_that("MICE-IMPUTE-SMC-004: brlogistic", {
  skip_on_cran()
  skip_if_not_installed("brglm2")
  set.seed(14)
  dat <- sim.logistic(3000)
  imp <- run.smc(dat, c("x", "x2"), y ~ x + x2 + z, smtype = "brlogistic")
  expect_recovers(imp, dat, quote(glm(y ~ x + x2 + z, family = binomial)))
})

test_that("MICE-IMPUTE-SMC-005: poisson", {
  skip_on_cran()
  set.seed(15)
  n <- 2000
  z <- rnorm(n)
  x <- 0.5 * z + rnorm(n)
  y <- rpois(n, exp(0.5 + 0.5 * x + 0.3 * z))
  full <- data.frame(y = y, z = z, x = x)
  dat <- ampute.mar(full, plogis(-1.5 + 0.5 * y))
  imp <- run.smc(dat, "x", y ~ x + z, smtype = "poisson")
  expect_recovers(imp, dat, quote(glm(y ~ x + z, family = poisson)))
})

test_that("MICE-IMPUTE-SMC-006: coxph, factor covariate by default", {
  skip_on_cran()
  set.seed(16)
  n <- 2000
  z <- rnorm(n)
  x <- 0.5 * z + rnorm(n)
  xf <- factor(rbinom(n, 1, plogis(0.5 * z)), labels = c("a", "b"))
  ev <- rexp(n, 0.1 * exp(0.5 * x + 0.5 * (xf == "b") + 0.5 * z))
  cens <- rexp(n, 0.05)
  t <- pmin(ev, cens)
  d <- as.integer(ev <= cens)
  full <- data.frame(t = t, d = d, z = z, x = x, xf = xf)
  dat <- ampute.mar(full, plogis(-1.5 + d), c("x", "xf"))
  expect_identical(
    inputs(dat, Surv(t, d) ~ x + xf + z, c("x", "xf"), smtype = "coxph")$method,
    c("", "", "", "norm", "logreg")
  )
  imp <- run.smc(dat, c("x", "xf"), Surv(t, d) ~ x + xf + z, smtype = "coxph")
  expect_recovers(
    imp,
    dat,
    quote(survival::coxph(survival::Surv(t, d) ~ x + xf + z))
  )
})

test_that("MICE-IMPUTE-SMC-007: compet, one formula for all causes", {
  skip_on_cran()
  set.seed(17)
  n <- 3000
  x1 <- rbinom(n, 1, 0.5)
  x2 <- 0.5 * x1 + rnorm(n)
  t1 <- rexp(n, 0.02 * exp(x1 + 0.5 * x2))
  t2 <- rexp(n, 0.02 * exp(-0.5 * x1 + x2))
  cens <- rexp(n, 0.01)
  t <- pmin(t1, t2, cens)
  d <- ifelse(t == cens, 0, ifelse(t == t1, 1, 2))
  full <- data.frame(t = t, d = d, x1 = x1, x2 = x2)
  dat <- ampute.mar(full, plogis(-1 + 0.5 * d), c("x1", "x2"))
  expect_identical(
    inputs(
      dat,
      Surv(t, d) ~ x1 + x2,
      c("x1", "x2"),
      smtype = "compet"
    )$smformula,
    c("Surv(t, d == 1) ~ x1 + x2", "Surv(t, d == 2) ~ x1 + x2")
  )
  imp <- run.smc(
    dat,
    c("x1", "x2"),
    Surv(t, d) ~ x1 + x2,
    smtype = "compet",
    maxit = 10
  )
  for (k in 1:2) {
    expect_recovers(
      imp,
      dat,
      bquote(survival::coxph(survival::Surv(t, d == .(k)) ~ x1 + x2))
    )
  }
})

test_that("MICE-IMPUTE-SMC-008: smc block plus pmm runs through pool()", {
  set.seed(18)
  dat <- sim.lm(300)
  dat$aux <- dat$x + rnorm(300)
  dat$aux[sample(300, 50)] <- NA
  dat$x2 <- rbinom(300, 1, 0.5)
  dat$x2[sample(300, 60)] <- NA
  imp <- run.smc(
    dat,
    c("x", "x2"),
    y ~ x + I(x^2) + x2 + z,
    smtype = "lm",
    smmethod = c(x2 = "logreg"),
    auxiliary = "aux",
    m = 2,
    maxit = 3
  )
  expect_identical(imp$method[["aux"]], "pmm")
  expect_false(anyNA(complete(imp, "long")))
  fit <- with(imp, lm(y ~ x + I(x^2) + x2 + z))
  expect_s3_class(pool(fit), "mipo")
  expect_length(imp$cycleState$smc, 2L)

  imp2 <- mice.mids(imp, maxit = 2, print = FALSE)
  expect_equal(imp2$iteration, 5)
  expect_s3_class(pool(with(imp2, lm(y ~ x + I(x^2) + x2 + z))), "mipo")
})

test_that("MICE-IMPUTE-SMC-009: the inputs of smcfcs.cycle()", {
  set.seed(19)
  dat <- sim.lm(100)
  dat$aux <- rnorm(100)
  dat$other <- rnorm(100)

  # default: smcfcs's own predictors, only the needed columns
  a <- inputs(dat, y ~ x + I(x^2) + z, "x", smtype = "lm")
  expect_identical(a$cols, c("y", "z", "x"))
  expect_identical(a$method, c("", "", "norm"))
  expect_identical(a$smformula, "y ~ x + I(x^2) + z")
  expect_null(a$predictorMatrix)
  expect_true(all(a$r[, 1:2]))
  expect_identical(a$r[, 3], !is.na(dat$x))

  # auxiliary: smcfcs's default plus the auxiliary variable
  a <- inputs(dat, y ~ x + I(x^2) + z, "x", smtype = "lm", auxiliary = "aux")
  expect_identical(a$cols, c("y", "z", "x", "aux"))
  pm <- matrix(0, 4, 4)
  pm[3, c(2, 4)] <- 1
  expect_identical(a$predictorMatrix, pm)

  # predictorMatrix in the format of smcfcs, by name
  upm <- matrix(1, 1, 1, dimnames = list("x", "other"))
  a <- inputs(dat, y ~ x + z, "x", smtype = "lm", predictorMatrix = upm)
  expect_identical(a$cols, c("y", "z", "x", "other"))
  pm <- matrix(0, 4, 4)
  pm[3, 4] <- 1
  expect_identical(a$predictorMatrix, pm)

  # the inputs do not depend on the current imputations, so that
  # smcfcs.cycle() reuses its setup
  b <- smc.args(dat)
  b2 <- b
  b2$data$x[is.na(dat$x)] <- rnorm(sum(is.na(dat$x)))
  i1 <- smc.inputs(b$data, y ~ x + z, b$r, b$where, b$ignore, "x", "lm")
  i2 <- smc.inputs(b2$data, y ~ x + z, b2$r, b2$where, b2$ignore, "x", "lm")
  expect_identical(i1, i2)
})

test_that("MICE-IMPUTE-SMC-014: a passive column in the block", {
  set.seed(22)
  dat <- sim.lm(300)
  dat$xsq <- dat$x^2
  imp <- run.smc(
    dat,
    c("x", "xsq"),
    y ~ x + xsq + z,
    smtype = "lm",
    smmethod = c(xsq = "x^2"),
    m = 2,
    maxit = 2
  )
  cmp <- complete(imp, "long")
  expect_equal(cmp$xsq, cmp$x^2)
  a <- inputs(
    dat,
    y ~ x + xsq + z,
    c("x", "xsq"),
    smtype = "lm",
    smmethod = c(xsq = "x^2")
  )
  expect_identical(a$method, c("", "", "norm", "x^2"))
})

test_that("MICE-IMPUTE-SMC-015: auxiliary variables take any mice method", {
  set.seed(23)
  dat <- sim.lm(300)
  dat$v <- dat$x + rnorm(300)
  dat$v[sample(300, 50)] <- NA
  dat$f <- factor(sample(c("a", "b", "c"), 300, TRUE))
  dat$f[sample(300, 40)] <- NA
  blocks <- make.blocks(list(smc = "x", "y", "z", "v", "f"))
  meth <- make.method(dat, blocks = blocks)
  meth[c("smc", "v", "f")] <- c("smc", "cart", "polyreg")
  imp <- suppressWarnings(mice(
    dat,
    blocks = blocks,
    method = meth,
    formulas = list(smc = y ~ x + I(x^2) + z),
    blots = list(smc = list(smtype = "lm", auxiliary = c("v", "f"))),
    m = 2,
    maxit = 2,
    seed = 1,
    print = FALSE
  ))
  expect_false(anyNA(complete(imp, "long")))
})

test_that("MICE-IMPUTE-SMC-010: default smmethod by type", {
  expect_identical(smc.default.method(c(1.5, 2), "x"), "norm")
  expect_identical(smc.default.method(c(0, 1, 1), "x"), "logreg")
  expect_identical(smc.default.method(c(TRUE, FALSE), "x"), "logreg")
  expect_identical(smc.default.method(factor(c("a", "b")), "x"), "logreg")
  expect_identical(smc.default.method(factor(c("a", "b", "c")), "x"), "mlogit")
  expect_identical(
    smc.default.method(factor(1:3, ordered = TRUE), "x"),
    "podds"
  )
  expect_error(smc.default.method(c("a", "b"), "x"), "set it in smmethod")
})

test_that("MICE-IMPUTE-SMC-011: clear errors", {
  set.seed(20)
  dat <- sim.lm(100)
  dat$aux <- rnorm(100)
  dat$aux[1:5] <- NA
  f <- y ~ x + z

  expect_error(
    inputs(dat, f, "x", smtype = "weibull"),
    "smtype \"weibull\" is not supported by mice.impute.smc"
  )
  expect_error(
    inputs(dat, f, "x", smtype = "flexsurv"),
    "smtype \"flexsurv\" is not supported"
  )
  expect_error(
    run.smc(dat, "x", f, smtype = "weibull", m = 1, maxit = 1),
    "smtype \"weibull\" is not supported"
  )
  expect_error(
    run.smc(dat, "x", f, m = 1, maxit = 1),
    "needs smtype in blots"
  )
  expect_error(
    run.smc(
      dat,
      "x",
      f,
      smtype = "lm",
      restrictions = list("x == 1 ~ a"),
      m = 1,
      maxit = 1
    ),
    "does not support restrictions; use smcfcs::smcfcs\\(\\) instead"
  )
  expect_error(
    run.smc(
      dat,
      "x",
      f,
      smtype = "lm",
      errorProneMatrix = matrix(0, 1, 1),
      m = 1,
      maxit = 1
    ),
    "does not support errorProneMatrix"
  )
  expect_error(
    run.smc(dat, c("x", "aux"), f, smtype = "lm", m = 1, maxit = 1),
    "exactly the incomplete variables .*; remove: aux"
  )
  dat2 <- dat
  dat2$z[1:3] <- NA
  expect_error(
    run.smc(dat2, "x", f, smtype = "lm", m = 1, maxit = 1),
    "exactly the incomplete variables .*; add: z"
  )
  expect_error(
    inputs(dat, f, "x", smtype = "lm", auxiliary = "x"),
    "must not be in the block: x"
  )
  expect_error(
    inputs(
      dat,
      f,
      "x",
      smtype = "lm",
      auxiliary = "aux",
      predictorMatrix = matrix(1, 1, 1, dimnames = list("x", "aux"))
    ),
    "either auxiliary or predictorMatrix"
  )
  a <- smc.args(dat)
  a$data$aux[1:5] <- NA
  expect_error(
    smc.inputs(a$data, f, a$r, a$where, a$ignore, "x", "lm", auxiliary = "aux"),
    "missing values; impute them in their own block: aux"
  )
  expect_error(
    inputs(dat, f, "x", smtype = "lm", smmethod = c(y = "norm")),
    "not incomplete covariates in the block: y"
  )
  expect_error(
    inputs(dat, y ~ x + nothere, "x", smtype = "lm"),
    "not in the data: nothere"
  )
  for (bad in c("pmm", "cart", "latnorm")) {
    expect_error(
      inputs(dat, f, "x", smtype = "lm", smmethod = c(x = bad)),
      paste0("smmethod \"", bad, "\" for x is not an smcfcs method")
    )
  }
  expect_error(
    run.smc(
      dat[, c("y", "z", "x")],
      "x",
      f,
      smtype = "lm",
      smmethod = c(x = "pmm"),
      m = 1,
      maxit = 1
    ),
    "smmethod \"pmm\" for x is not an smcfcs method; use one of norm"
  )
  expect_error(
    inputs(dat, f, "x", smtype = "lm", smmethod = c(x = "~I(z^2)")),
    "is a mice passive method"
  )
  expect_error(
    inputs(dat, f, "x", smtype = "lm", smmethod = c(x = "z^")),
    "not an smcfcs method"
  )

  sdat <- data.frame(t = rexp(100), d = rbinom(100, 1, 0.7), x = rnorm(100))
  sdat$x[1:10] <- NA
  sdat$t[1:3] <- NA
  expect_error(
    inputs(sdat, Surv(t, d) ~ x, c("t", "x"), smtype = "coxph"),
    "the outcome must be complete; incomplete: t"
  )

  a <- smc.args(dat[, c("y", "z", "x")])
  a$where[1, "x"] <- TRUE
  a$where[which(is.na(dat$x))[1], "x"] <- FALSE
  expect_error(
    smc.inputs(a$data, f, a$r, a$where, a$ignore, "x", "lm"),
    "needs where equal to is.na\\(data\\)"
  )
  a <- smc.args(dat[, c("y", "z", "x")])
  a$ignore[1] <- TRUE
  expect_error(
    smc.inputs(a$data, f, a$r, a$where, a$ignore, "x", "lm"),
    "does not support ignore"
  )
})

test_that("MICE-IMPUTE-SMC-012: rejection sampling failures are logged", {
  set.seed(21)
  dat <- sim.lm(200)
  imp <- run.smc(
    dat,
    "x",
    y ~ x + I(x^2) + z,
    smtype = "lm",
    rjlimit = 1,
    m = 2,
    maxit = 2
  )
  log <- imp$loggedEvents
  expect_identical(log$dep, c("smc", "smc"))
  expect_equal(log$im, c(1, 2))
  expect_true(all(grepl(
    "^[0-9]+ rejection sampling failures? \\([0-9.]+%\\)(; increase rjlimit)?$",
    log$out
  )))
  # one draw per missing x per iteration
  nmis <- sum(is.na(dat$x))
  expect_identical(
    vapply(imp$cycleState$smc, function(s) s$rjDrawCount, numeric(1)),
    c(2, 2) * nmis
  )
})

test_that("MICE-IMPUTE-SMC-013: miceadds keeps its own mice.impute.smcfcs()", {
  skip_on_cran()
  skip_if_not_installed("miceadds")
  expect_false(exists("mice.impute.smcfcs", envir = asNamespace("mice")))
  # example 2 of ?miceadds::mice.impute.smcfcs, smaller
  set.seed(50)
  n <- 300
  x <- stats::rnorm(n)
  z <- stats::rnorm(n)
  y <- 0.5 * z + x + x^2 + stats::rnorm(n)
  mm <- stats::runif(n)
  x[sample(1:n, size = 110, prob = mm)] <- NA
  z[sample(1:n, size = 140, prob = mm)] <- NA
  y[sample(1:n, size = 150, prob = mm)] <- NA
  df <- data.frame(x = x, y = y, z = z)
  ns <- asNamespace("miceadds")
  local_fun <- get("mice.impute.smcfcs", envir = ns)
  assign("mice.impute.smcfcs", local_fun, envir = globalenv())
  on.exit(rm("mice.impute.smcfcs", envir = globalenv()), add = TRUE)
  imp <- suppressWarnings(
    mice(
      df,
      method = "smcfcs",
      sm = y ~ z + x + I(x^2),
      m = 2,
      maxit = 2,
      print = FALSE
    )
  )
  expect_false(anyNA(complete(imp)))
  expect_s3_class(pool(with(imp, stats::lm(y ~ z + x + I(x^2)))), "mipo")
})
