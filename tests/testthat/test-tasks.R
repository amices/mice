context("tasks")

train <- function(data, ..., m = 2, maxit = 1, seed = 1) {
  mice(data, tasks = "train", m = m, maxit = maxit, seed = seed, print = FALSE, ...)
}
fill <- function(data, models, ..., m = 2, maxit = 1, seed = 1) {
  mice(
    data,
    tasks = "fill",
    models = models,
    m = m,
    maxit = maxit,
    seed = seed,
    print = FALSE,
    ...
  )
}
trained <- train(nhanes2)

test_that("TASKS-001: task impute is the default and stores no models", {
  imp1 <- mice(nhanes2, print = FALSE, seed = 1)
  imp2 <- mice(nhanes2, tasks = "impute", print = FALSE, seed = 1)
  expect_identical(imp1$imp, imp2$imp)
  expect_null(imp2$models)
  expect_identical(imp2$store, "impute")
})

test_that("TASKS-002: task train stores models for all variables and imputations", {
  # age is complete, but is also trained
  expect_identical(names(trained$models), names(nhanes2))
  expect_true(all(lengths(trained$models) == 2L))
  expect_identical(trained$models$bmi[[1]]$setup$method, "pmm")
  expect_identical(trained$models$bmi[[1]]$class, "numeric")
  expect_identical(trained$store, "train")
  expect_false(anyNA(complete(trained)))
})

test_that("TASKS-003: fill recycles models if m is larger", {
  imp <- fill(nhanes2, trained$models, m = 5)
  expect_identical(imp$m, 5)
  expect_false(anyNA(complete(imp, "long")))
})

test_that("TASKS-004: fill works for a single row and constant predictors", {
  imp <- fill(nhanes2[1, ], trained$models)
  expect_false(anyNA(complete(imp)))
  new <- nhanes2[1:8, ]
  new$age <- nhanes2$age[1]
  new$hyp <- nhanes2$hyp[2]
  imp <- fill(new, trained$models)
  expect_false(anyNA(complete(imp)))
})

test_that("TASKS-005: fill does not change the models", {
  before <- trained$models
  imp <- fill(nhanes2, trained$models)
  expect_identical(trained$models, before)
})

test_that("TASKS-006: fully synthetic data can be created", {
  dataset <- complete(trained)
  tr <- train(dataset)
  imp <- fill(dataset, tr$models, where = make.where(dataset, "all"))
  expect_true(all(imp$nmis == 0))
  expect_identical(dim(imp$imp$bmi), c(25L, 2L))
  expect_false(anyNA(complete(imp)))
})

test_that("TASKS-007: a mismatch between model and data gives an error", {
  new <- nhanes2
  levels(new$age) <- c("a", "b", "c")
  expect_error(fill(new, trained$models), "do not match the model")
  expect_error(fill(nhanes2[, -1], trained$models), "do not match the model")
  expect_error(
    mice(nhanes2, tasks = "fill", print = FALSE),
    "needs trained models"
  )
})

test_that("TASKS-008: invalid tasks give an error", {
  expect_error(mice(nhanes2, tasks = "guess"), "Invalid task")
  expect_error(mice(nhanes2, tasks = c("train", "fill")), "length of `tasks`")
  expect_error(
    mice(nhanes2, tasks = "train", method = "cart"),
    "does not support"
  )
  dates <- data.frame(d = Sys.Date() + 1:10, x = c(NA, rnorm(9)))
  expect_error(mice(dates, tasks = "train"), "date and time")
})

test_that("TASKS-009: tasks can differ by variable", {
  tasks <- make.tasks(nhanes2)
  tasks["bmi"] <- "train"
  imp1 <- mice(nhanes2, tasks = tasks, m = 2, maxit = 1, print = FALSE)
  expect_identical(names(imp1$models), "bmi")
  tasks["bmi"] <- "fill"
  imp2 <- mice(
    nhanes2,
    tasks = tasks,
    models = imp1$models,
    m = 2,
    maxit = 1,
    print = FALSE
  )
  expect_false(anyNA(complete(imp2)))
  expect_identical(imp1$models, imp2$models)
})

test_that("TASKS-010: compact objects store only the models", {
  imp <- train(nhanes2, compact = TRUE)
  expect_null(imp$data)
  expect_identical(imp$models, trained$models)
  expect_error(complete(imp), "compact")
  expect_error(mice.mids(imp), "compact")
})

test_that("TASKS-011: mice.mids() continues training", {
  imp <- mice.mids(trained, maxit = 2, print = FALSE)
  expect_identical(imp$store, "train")
  expect_identical(names(imp$models), names(nhanes2))
  imp2 <- train(nhanes2, maxit = 3)
  expect_equal(imp$models, imp2$models)
  expect_error(
    mice.mids(fill(nhanes2, trained$models)),
    "does not store the models"
  )
})

test_that("TASKS-012: cbind, rbind, ibind and filter keep the models", {
  other <- nhanes2
  names(other) <- paste0(names(other), "2")
  both <- cbind(trained, train(other))
  expect_identical(names(both$models), c(names(nhanes2), names(other)))
  expect_identical(names(both$tasks), names(both$data))
  expect_warning(dup <- cbind(trained, trained), "dropped")
  expect_identical(names(dup$models), names(nhanes2))
  expect_identical(cbind(trained, z = 1:25)$tasks[["z"]], "impute")
  expect_identical(rbind(trained, trained)$models, trained$models)
  expect_identical(
    filter(trained, seq_len(25) < 10)$models,
    trained$models
  )
  more <- ibind(trained, train(nhanes2, seed = 2))
  expect_identical(lengths(more$models), c(age = 4L, bmi = 4L, hyp = 4L, chl = 4L))
  expect_error(ibind(trained, mice(nhanes2, print = FALSE, maxit = 1)), "tasks")
})

test_that("TASKS-013: custom methods without task argument work", {
  mice.impute.mymean <<- function(y, ry, x, wy, type) mean(y[ry])
  on.exit(rm(mice.impute.mymean, envir = globalenv()))
  imp <- mice(nhanes, method = "mymean", m = 1, maxit = 1, print = FALSE)
  expect_false(anyNA(complete(imp)))
})

test_that("TASKS-014: train with future = TRUE stores all models", {
  skip_if_not_installed("future.apply")
  imp1 <- train(nhanes2, future = TRUE)
  expect_identical(lapply(imp1$models, length), lapply(trained$models, length))
  expect_false(identical(imp1$models$bmi[[1]], imp1$models$bmi[[2]]))
  imp2 <- fill(nhanes2, imp1$models, future = TRUE)
  expect_false(anyNA(complete(imp2, "long")))
})

test_that("TASKS-015: filled categories follow the model probabilities", {
  set.seed(1)
  n <- 4000
  x <- rnorm(n)
  y <- cut(
    x + rlogis(n),
    c(-Inf, -2, -0.5, 1, Inf),
    labels = c("d", "b", "a", "c")
  )
  for (method in c("polyreg", "polr", "pmm")) {
    data <- data.frame(y = factor(y, ordered = method == "polr"), x = x)
    tasks <- c(y = "train", x = "impute")
    tr <- mice(
      data,
      tasks = tasks,
      method = c(method, "pmm"),
      m = 1,
      maxit = 1,
      print = FALSE
    )
    new <- data
    new$y[-1] <- NA
    tasks["y"] <- "fill"
    imp <- mice(new, tasks = tasks, models = tr$models, m = 1, maxit = 1, print = FALSE)
    p1 <- prop.table(table(data$y))
    p2 <- prop.table(table(complete(imp)$y))
    if (method != "pmm") {
      expect_true(all(abs(p1 - p2) < 0.03), label = method)
    }
    expect_identical(names(p1), names(p2))
  }
})

test_that("TASKS-016: fill gives the probabilities of predict()", {
  set.seed(2)
  x <- cbind(a = rnorm(300), b = rnorm(300))
  y <- cut(x[, 1] + rlogis(300), c(-Inf, -1, 1, Inf), labels = c("p", "q", "r"))
  new <- x[rep(1, 20000), ]
  for (type in c("polyreg", "polr")) {
    model <- new.env()
    f <- get(paste0("mice.impute.", type))
    yy <- factor(y, ordered = type == "polr")
    f(yy, rep(TRUE, 300), x, rep(FALSE, 300), task = "train", model = model)
    out <- mice:::categorical.fill(new, model)
    fit <- if (type == "polr") MASS::polr(yy ~ x) else nnet::multinom(yy ~ x, trace = FALSE)
    p <- predict(fit, type = "probs")[1, ]
    # the model has some augmented data, so differs a little from fit
    expect_true(all(abs(prop.table(table(out))[names(p)] - p) < 0.03))
  }
})

test_that("TASKS-017: logical variables can be trained and filled", {
  data <- nhanes
  data$hyp <- data$hyp == 2
  tr <- train(data, maxit = 2)
  expect_identical(tr$models$hyp[[1]]$class, "logical")
  expect_true("hyp" %in% tr$models$bmi[[1]]$xnames)
  imp <- fill(data, tr$models, maxit = 2)
  expect_true(is.logical(complete(imp)$hyp))
})

test_that("TASKS-018: passive variables can be combined with train and fill", {
  data <- transform(nhanes, ratio = chl / bmi)
  meth <- make.method(data)
  meth["ratio"] <- "~ I(chl / bmi)"
  pred <- make.predictorMatrix(data)
  pred[, "ratio"] <- 0
  tr <- train(data, method = meth, predictorMatrix = pred)
  expect_identical(tr$tasks[["ratio"]], "impute")
  imp <- fill(data, tr$models, method = meth, predictorMatrix = pred)
  cmp <- complete(imp)
  expect_equal(as.numeric(cmp$ratio), cmp$chl / cmp$bmi)
})
