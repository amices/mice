blocks <- make.blocks(list(a = c("bmi", "chl"), "hyp"))

test_that("MICE-MIDS-001: continued chains equal those of a single run", {
  full <- mice(
    nhanes,
    blocks = blocks,
    m = 2,
    maxit = 3,
    seed = 1,
    print = FALSE
  )
  part <- mice(
    nhanes,
    blocks = blocks,
    m = 2,
    maxit = 1,
    seed = 1,
    print = FALSE
  )
  cont <- mice.mids(part, maxit = 2, print = FALSE)
  expect_identical(cont$imp, full$imp)
  expect_identical(cont$chainMean, full$chainMean)
  expect_identical(cont$chainVar, full$chainVar)
})

test_that("MICE-MIDS-002: chains keep all columns in data order", {
  imp <- mice(
    nhanes,
    blocks = blocks,
    m = 2,
    maxit = 1,
    seed = 1,
    print = FALSE
  )
  cont <- mice.mids(
    mice.mids(imp, maxit = 1, print = FALSE),
    maxit = 1,
    print = FALSE
  )
  expect_identical(rownames(cont$chainMean), names(nhanes))
  expect_equal(dim(cont$chainMean), c(ncol(nhanes), 3L, 2L))
  last <- sapply(seq_len(2), function(i) mean(cont$imp$bmi[[i]]))
  expect_equal(unname(cont$chainMean["bmi", 3, ]), last)
  expect_no_error(plot(cont))
})
