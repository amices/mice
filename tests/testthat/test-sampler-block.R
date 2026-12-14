# Block methods: blots, the completed data with r, and a state per block
# and chain. The probe methods record what the sampler passes to them.
probe <- new.env()

# a block method without r: gets the block's missing cells as NA
mice.impute.probeplain <- function(data, format = "imputes", ...) {
  probe$plain <- list(data = data, dots = list(...))
  out <- list()
  for (j in c("bmi", "chl")) {
    out[[j]] <- rep(1, sum(is.na(data[[j]])))
  }
  out
}

# a block method with r and a state: imputes the number of calls in the
# chain, and counts as many rejection sampling failures if fail = TRUE
mice.impute.probestate <- function(
  data,
  r,
  where,
  ignore,
  cycleState,
  vars,
  fail = FALSE,
  format = "imputes",
  ...
) {
  probe$state <- list(
    data = data,
    r = r,
    where = where,
    ignore = ignore,
    vars = vars,
    dots = list(...)
  )
  n <- if (is.null(cycleState)) 1 else cycleState$n + 1
  out <- list()
  for (j in vars) {
    out[[j]] <- rep(n, sum(!r[, j]))
  }
  attr(out, "cycleState") <- list(n = n, rjFailCount = if (fail) n else 0)
  out
}
assign("mice.impute.probeplain", mice.impute.probeplain, envir = globalenv())
assign("mice.impute.probestate", mice.impute.probestate, envir = globalenv())

blk <- make.blocks(list(B1 = c("bmi", "chl"), B2 = "hyp"))

# the imputations of all variables in blocks B1 and B2 in each chain
state.imps <- function(imp) {
  unlist(lapply(c("bmi", "chl", "hyp"), function(j) as.matrix(imp$imp[[j]])))
}

run.state <- function(
  m = 3,
  maxit = 3,
  fail = FALSE,
  future = FALSE,
  ...
) {
  suppressWarnings(mice(
    nhanes,
    blocks = blk,
    method = c("probestate", "probestate"),
    blots = list(
      B1 = list(vars = c("bmi", "chl"), fail = fail),
      B2 = list(vars = "hyp", fail = fail)
    ),
    m = m,
    maxit = maxit,
    seed = 1,
    print = FALSE,
    future = future,
    ...
  ))
}

test_that("SAMPLER-BLOCK-001: a method without r gets NA and blots", {
  imp <- mice(
    nhanes,
    blocks = make.blocks(list(B1 = c("bmi", "chl"), "hyp")),
    method = c("probeplain", "pmm"),
    blots = list(B1 = list(extra = 5)),
    m = 1,
    maxit = 1,
    seed = 1,
    print = FALSE
  )
  d <- probe$plain$data
  expect_identical(is.na(d$bmi), is.na(nhanes$bmi))
  expect_identical(is.na(d$chl), is.na(nhanes$chl))
  expect_false(anyNA(d$hyp))
  expect_identical(probe$plain$dots$extra, 5)
  expect_named(probe$plain$dots, c("type", "extra"))
})

test_that("SAMPLER-BLOCK-002: a method with r gets completed data", {
  ign <- rep(c(FALSE, TRUE), c(20, 5))
  imp <- run.state(m = 1, maxit = 1, ignore = ign)
  s <- probe$state
  expect_false(anyNA(s$data))
  expect_identical(s$r, !is.na(nhanes))
  expect_identical(s$where, is.na(nhanes))
  expect_identical(s$ignore, ign)
  expect_identical(s$vars, "hyp")
  expect_named(s$dots, "type")
})

test_that("SAMPLER-BLOCK-003: blots reach jomoImpute, panImpute and mpmm", {
  skip_if_not_installed("mitml")
  blk1 <- make.blocks(list(c("bmi", "chl", "hyp"), "age"))
  pred <- make.predictorMatrix(nhanes, blk1)
  pred["B1", "hyp"] <- -2
  for (meth in c("jomoImpute", "panImpute")) {
    run <- function(...) {
      suppressWarnings(mice(
        nhanes,
        blocks = blk1,
        method = c(meth, "pmm"),
        pred = pred,
        maxit = 1,
        m = 2,
        seed = 1,
        print = FALSE,
        ...
      ))
    }
    a <- run(blots = list(B1 = list(n.burn = 10)))
    b <- run(n.burn = 10)
    d <- run()
    expect_identical(a$imp, b$imp)
    expect_false(identical(a$imp, d$imp))
  }

  set.seed(1)
  x <- rnorm(100)
  dat <- data.frame(y = x + rnorm(100), x = x, x2 = x^2)
  dat[as.logical(rbinom(100, 1, 0.25)), c("x", "x2")] <- NA
  run <- function(...) {
    mice(
      dat,
      blocks = list("y", B2 = c("x", "x2")),
      method = c("", "mpmm"),
      m = 1,
      maxit = 1,
      seed = 1,
      print = FALSE,
      ...
    )
  }
  expect_identical(run(blots = list(B2 = list(foo = 1)))$imp, run()$imp)
})

test_that("SAMPLER-BLOCK-004: blots that clash give an error", {
  skip_if_not_installed("mitml")
  blk1 <- make.blocks(list(c("bmi", "chl", "hyp"), "age"))
  expect_error(
    mice(
      nhanes,
      blocks = blk1,
      method = c("jomoImpute", "pmm"),
      blots = list(B1 = list(n.burn = 10)),
      n.burn = 20,
      maxit = 1,
      m = 1,
      print = FALSE
    ),
    "matched by multiple actual arguments"
  )
  expect_error(
    mice(
      nhanes,
      blocks = blk1,
      method = c("jomoImpute", "pmm"),
      blots = list(B1 = list(type = 1)),
      maxit = 1,
      m = 1,
      print = FALSE
    ),
    "cannot set argument\\(s\\) set by mice: type"
  )
})

test_that("SAMPLER-BLOCK-005: the state chains per block and chain", {
  imp <- run.state()
  expect_true(all(state.imps(imp) == 3))
  expect_named(imp$cycleState, c("B1", "B2"))
  expect_length(imp$cycleState$B1, 3L)
  expect_identical(imp$cycleState$B2[[3]]$n, 3)
  expect_null(mice(nhanes, maxit = 1, print = FALSE)$cycleState)
})

test_that("SAMPLER-BLOCK-006: futures keep the state of their own chain", {
  skip_if_not_installed("future")
  skip_if_not_installed("future.apply")
  oldplan <- future::plan(future::sequential)
  on.exit(future::plan(oldplan), add = TRUE)
  seq <- run.state(fail = TRUE)
  fut <- run.state(fail = TRUE, future = TRUE)
  expect_identical(state.imps(fut), state.imps(seq))
  expect_identical(fut$cycleState, seq$cycleState)
  cols <- c("it", "im", "dep", "meth", "out")
  expect_identical(fut$loggedEvents[, cols], seq$loggedEvents[, cols])

  fut2 <- suppressWarnings(mice.mids(fut, maxit = 2, print = FALSE))
  expect_true(all(state.imps(fut2) == 5))
})

test_that("SAMPLER-BLOCK-007: mice.mids() continues the state", {
  imp1 <- run.state(maxit = 2)
  imp2 <- mice.mids(imp1, maxit = 3, print = FALSE)
  expect_true(all(state.imps(imp2) == 5))
  expect_identical(imp2$cycleState$B1[[2]]$n, 5)
})

test_that("SAMPLER-BLOCK-008: fail counts are logged once per call", {
  imp1 <- run.state(maxit = 2, fail = TRUE)
  log1 <- imp1$loggedEvents
  expect_identical(nrow(log1), 6L)
  expect_identical(log1$it, rep(2, 6))
  expect_identical(log1$im, rep(1:3, each = 2))
  expect_identical(log1$dep, rep(c("B1", "B2"), 3))
  expect_true(all(grepl(
    "^2 rejection sampling failures; increase rjlimit$",
    log1$out
  )))

  imp2 <- suppressWarnings(mice.mids(imp1, maxit = 3, print = FALSE))
  log2 <- imp2$loggedEvents
  expect_identical(nrow(log2), 12L)
  new <- log2[7:12, ]
  expect_identical(new$it, rep(5, 6))
  expect_true(all(grepl(
    "^3 rejection sampling failures; increase rjlimit$",
    new$out
  )))

  expect_null(run.state(maxit = 2)$loggedEvents)
})

test_that("SAMPLER-BLOCK-009: ibind() joins the states of the chains", {
  a <- run.state(m = 2, maxit = 2)
  b <- run.state(m = 1, maxit = 1)
  ab <- ibind(a, b)
  expect_length(ab$cycleState$B1, 3L)
  expect_identical(
    vapply(ab$cycleState$B2, function(s) s$n, numeric(1)),
    c(2, 2, 1)
  )
  ab2 <- mice.mids(ab, maxit = 1, print = FALSE)
  expect_identical(
    vapply(ab2$cycleState$B2, function(s) s$n, numeric(1)),
    c(3, 3, 2)
  )
})

test_that("SAMPLER-BLOCK-010: the state reaches multisession workers", {
  skip_on_cran()
  skip_if_not_installed("future")
  skip_if_not_installed("future.apply")
  skip_if(mice_is_dev_loaded(), "workers would load the installed mice")
  seq <- run.state(fail = TRUE)
  fut <- with_workers(run.state(fail = TRUE, future = TRUE))
  expect_identical(fut$cycleState, seq$cycleState)
  fut2 <- with_workers(suppressWarnings(
    mice.mids(fut, maxit = 2, print = FALSE)
  ))
  expect_true(all(state.imps(fut2) == 5))
  expect_identical(nrow(fut2$loggedEvents), 12L)
})

test_that("SAMPLER-BLOCK-011: a method with a block argument gets its block", {
  mice.impute.probeblock <- function(data, r, block, format = "imputes", ...) {
    probe$block <- block
    out <- list()
    for (j in block) {
      out[[j]] <- data[!r[, j], j]
    }
    out
  }
  assign("mice.impute.probeblock", mice.impute.probeblock, envir = globalenv())
  on.exit(rm("mice.impute.probeblock", envir = globalenv()), add = TRUE)
  imp <- mice(
    nhanes,
    blocks = make.blocks(list(B1 = c("chl", "bmi"), "hyp")),
    method = c("probeblock", "pmm"),
    m = 1,
    maxit = 1,
    print = FALSE
  )
  expect_identical(probe$block, c("chl", "bmi"))
  expect_error(
    mice(
      nhanes,
      blocks = make.blocks(list(B1 = c("chl", "bmi"), "hyp")),
      method = c("probeblock", "pmm"),
      blots = list(B1 = list(block = "age")),
      m = 1,
      maxit = 1,
      print = FALSE
    ),
    "cannot set argument\\(s\\) set by mice: block"
  )
})

rm(
  list = c("mice.impute.probeplain", "mice.impute.probestate"),
  envir = globalenv()
)

test_that("SAMPLER-BLOCK-012: short messages for the fail counts", {
  expect_identical(
    fail.counts.message(c(rj = 1, flexsurv = 0)),
    "1 rejection sampling failure; increase rjlimit"
  )
  expect_identical(
    fail.counts.message(c(rj = 3, flexsurv = 2)),
    c(
      "3 rejection sampling failures; increase rjlimit",
      "2 flexsurv fit failures"
    )
  )
  expect_identical(fail.counts.message(c(rj = 0, flexsurv = 0)), character(0))
})

test_that("SAMPLER-BLOCK-013: failures as a percentage of the draws", {
  expect_identical(
    fail.counts.message(c(rj = 3, rjdraws = 4740, flexsurv = 0)),
    "3 rejection sampling failures (0.063%)"
  )
  expect_identical(
    fail.counts.message(c(rj = 1, rjdraws = 100, flexsurv = 0)),
    "1 rejection sampling failure (1%)"
  )
  expect_identical(
    fail.counts.message(c(rj = 5, rjdraws = 200, flexsurv = 0)),
    "5 rejection sampling failures (2.5%); increase rjlimit"
  )
  expect_identical(
    fail.counts.message(c(rj = 2, rjdraws = 0, flexsurv = 0)),
    "2 rejection sampling failures; increase rjlimit"
  )
})
