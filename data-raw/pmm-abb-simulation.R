# Simulation of predictive mean matching with and without the approximate
# Bayesian bootstrap (argument abb of mice.impute.pmm()). Run from the
# package root:
#
#   Rscript data-raw/pmm-abb-simulation.R
#
# The results are saved in data-raw/data/pmm-abb-simulation.csv. Takes about
# 31 minutes on 8 cores. Every replication sets its own seed, so the results
# do not depend on the number of cores.

library(mice)
library(future.apply)

nsim <- 1000 # number of replications
m <- 20 # number of imputations
plan(multisession, workers = max(1, parallelly::availableCores() - 2))

# Data ---------------------------------------------------------------------

# three correlated predictors, unit variance, correlation 0.3
predictors <- function(n) {
  u <- rnorm(n) * sqrt(0.3)
  x <- matrix(rnorm(3 * n) * sqrt(0.7), n) + u
  colnames(x) <- c("x1", "x2", "x3")
  as.data.frame(x)
}

# outcome with unit variance, explained variance r2
outcome <- function(x, r2) {
  z <- x$x1 + x$x2 + x$x3
  # var(z) = 3 + 6 * 0.3
  sqrt(r2) * z / sqrt(4.8) + sqrt(1 - r2) * rnorm(nrow(x))
}

# a function per design, which returns complete data
designs <- list(
  # no predictors
  none = function(n, r2) data.frame(y = rnorm(n)),
  # one categorical predictor
  group = function(n, r2) {
    g <- sample(3, n, replace = TRUE)
    y <- sqrt(r2) * (g - 2) / sqrt(2 / 3) + sqrt(1 - r2) * rnorm(n)
    data.frame(y, g = factor(g), x1 = g - 2)
  },
  # three numeric predictors
  linear = function(n, r2) {
    x <- predictors(n)
    data.frame(y = outcome(x, r2), x)
  },
  # a skewed outcome
  skewed = function(n, r2) {
    x <- predictors(n)
    data.frame(y = exp(outcome(x, r2)), x)
  },
  # an outcome with three ordered categories
  factor = function(n, r2) {
    x <- predictors(n)
    y <- cut(outcome(x, r2), c(-Inf, -0.7, 0.7, Inf), labels = c("a", "b", "c"))
    data.frame(y = y, x)
  },
  # missing data in the outcome and in two predictors
  chained = function(n, r2) {
    x <- predictors(n)
    data.frame(y = outcome(x, r2), x)
  }
)

# probability p of missing data, at random given x1 for MAR
amputate <- function(data, design, p, mechanism) {
  n <- nrow(data)
  prob <- rep(p, n)
  if (mechanism == "MAR") {
    # missing data mostly at high x1
    a <- uniroot(function(a) mean(plogis(a + 1.5 * data$x1)) - p, c(-20, 20))
    prob <- plogis(a$root + 1.5 * data$x1)
  }
  data$y[runif(n) < prob] <- NA
  if (design == "chained") {
    # missing data at random given x1, which is complete
    data$x2[runif(n) < prob] <- NA
    data$x3[runif(n) < prob] <- NA
  }
  if (design == "group") {
    # x1 is the numeric version of g
    data$x1 <- NULL
  }
  data
}

# Analysis -------------------------------------------------------------

# estimates and variances of the mean, and of the slope of x1 (if any)
analyse <- function(data, design) {
  y <- data$y
  if (is.factor(y)) {
    y <- as.numeric(y == "c")
  }
  out <- c(mean(y), var(y) / length(y))
  if (design == "none") {
    return(c(out, NA, NA))
  }
  if (design == "group") {
    # difference between groups 3 and 1
    f <- lm(y ~ data$g)
    b <- summary(f)$coefficients[3, ]
  } else {
    f <- lm(y ~ x1 + x2 + x3, data = data.frame(data[-1], y = y))
    b <- summary(f)$coefficients["x1", ]
  }
  c(out, b[[1]], b[[2]]^2)
}

simulate <- function(seed, design, n, r2, p, mechanism, true) {
  # explicit kinds: future.seed = TRUE leaves the workers with L'Ecuyer-CMRG
  set.seed(
    seed,
    kind = "Mersenne-Twister",
    normal.kind = "Inversion",
    sample.kind = "Rejection"
  )
  complete <- designs[[design]](n, r2)
  data <- amputate(complete, design, p, mechanism)
  methods <- c("pmm", "abb", if (design != "factor") "norm")
  if (design == "none") {
    # mice() needs at least two columns
    data$one <- 1
  }
  incomplete <- colSums(is.na(data)) > 0
  out <- lapply(methods, function(method) {
    blots <- lapply(data, function(y) list(abb = TRUE))
    meth <- if (method == "norm") "norm" else "pmm"
    imp <- suppressWarnings(mice(
      data,
      method = ifelse(incomplete, meth, ""),
      m = m,
      maxit = if (design == "chained") 5 else 1,
      blots = if (method == "abb") blots,
      print = FALSE
    ))
    q <- vapply(
      seq_len(m),
      function(i) analyse(complete(imp, i), design),
      numeric(4)
    )
    out <- NULL
    for (k in 1:2) {
      p <- pool.scalar(q[2 * k - 1, ], q[2 * k, ], n = n, k = k)
      error <- p$qbar - true[k]
      out <- c(out, error, p$t, abs(error) <= qt(0.975, p$df) * sqrt(p$t))
    }
    out
  })
  out <- do.call(rbind, out)
  rownames(out) <- methods
  out
}

# Scenarios ------------------------------------------------------------

none <- expand.grid(
  design = "none",
  n = c(200, 1000),
  r2 = 0,
  p = c(0.1, 0.2, 0.3, 0.5, 0.7),
  mechanism = "MCAR",
  stringsAsFactors = FALSE
)
others <- expand.grid(
  design = setdiff(names(designs), "none"),
  n = c(200, 1000),
  r2 = c(0.2, 0.6),
  p = c(0.2, 0.5),
  mechanism = c("MCAR", "MAR"),
  stringsAsFactors = FALSE
)
scenarios <- rbind(none, others)
scenarios <- scenarios[order(match(scenarios$design, names(designs))), ]

results <- list()
for (s in seq_len(nrow(scenarios))) {
  sc <- scenarios[s, ]
  # population values
  set.seed(1)
  big <- designs[[sc$design]](1e6, sc$r2)
  true <- analyse(big, sc$design)[c(1, 3)]
  sims <- future_lapply(
    seq_len(nsim),
    function(seed) {
      tryCatch(
        simulate(seed, sc$design, sc$n, sc$r2, sc$p, sc$mechanism, true),
        error = function(e) conditionMessage(e)
      )
    },
    future.seed = TRUE,
    # the functions in the list designs call other functions of this script,
    # which future does not find by itself
    future.globals = structure(TRUE, add = as.vector(lsf.str()))
  )
  ok <- vapply(sims, is.matrix, NA)
  if (any(!ok)) {
    message(sum(!ok), " failures, e.g. ", sims[!ok][[1]])
  }
  a <- simplify2array(sims[ok])
  for (method in rownames(a)) {
    z <- t(a[method, , ])
    results[[length(results) + 1]] <- data.frame(
      sc,
      method = method,
      nsim = nrow(z),
      mean.bias = mean(z[, 1]),
      mean.ratio = sqrt(mean(z[, 2])) / sd(z[, 1]),
      mean.coverage = mean(z[, 3]),
      slope.bias = mean(z[, 4]),
      slope.ratio = sqrt(mean(z[, 5])) / sd(z[, 4]),
      slope.coverage = mean(z[, 6])
    )
  }
  message("scenario ", s, " of ", nrow(scenarios))
}
results <- do.call(rbind, results)
num <- vapply(results, is.double, NA)
results[num] <- round(results[num], 4)
write.csv(
  results,
  "data-raw/data/pmm-abb-simulation.csv",
  row.names = FALSE
)
