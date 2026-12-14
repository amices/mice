# Coverage of methods polyreg, polr, lda and cart with and without bootstrap
#
# Produces the table in NEWS.md of mice 3.20.4. Run from the package root:
#
#   Rscript data-raw/bootstrap-coverage.R
#
# Takes about half a minute on 8 cores. Requires an installed mice >= 3.20.4.
# The results do not depend on the number of cores, since every replication sets
# its own seed.
#
# Design
# - Two complete standard normal covariates x1 and x2. The outcome y depends on
#   the linear predictor x1 + 0.5 * x2. It is categorical (three categories,
#   by cutting the linear predictor plus logistic noise) or numeric (normal
#   noise).
# - About 50% of y is missing at random, with probability plogis(0.5 * x1).
# - Only y is incomplete, so one iteration suffices.
# - Estimands, for categorical y: the proportion of the first category "a", and
#   the slope of the regression of x1 on the indicator of category "a". For
#   numeric y: the mean of y, and the slope of the regression of y on x1.

library(mice)
library(future.apply)
stopifnot(packageVersion("mice") >= "3.20.4")

nsim <- 600 # number of replications
n <- 100 # sample size
m <- 20 # number of imputations
plan(multisession, workers = max(1, parallelly::availableCores() - 2))

# label in the table, and method of mice()
conditions <- c(
  "polyreg" = "polyreg",
  "polr" = "polr",
  "lda" = "lda",
  "cart (factor)" = "cart",
  "cart (numeric)" = "cart"
)

cut_outcome <- function(z) {
  cut(z, c(-Inf, -1, 1, Inf), labels = c("a", "b", "c"))
}

# estimates and standard errors from one completed data set
analyse <- function(data, numeric) {
  if (numeric) {
    z <- data$y
    fit <- lm(y ~ x1, data = data)
  } else {
    data$z <- z <- as.numeric(data$y == "a")
    fit <- lm(x1 ~ z, data = data)
  }
  c(mean(z), sd(z) / sqrt(nrow(data)), coef(summary(fit))[2, 1:2])
}

# one replication: array of estimate by estimand by bootstrap
simulate <- function(seed, method, numeric) {
  # explicit kinds: future.seed = TRUE leaves the workers with L'Ecuyer-CMRG
  set.seed(
    seed,
    kind = "Mersenne-Twister",
    normal.kind = "Inversion",
    sample.kind = "Rejection"
  )
  x1 <- rnorm(n)
  x2 <- rnorm(n)
  z <- x1 + 0.5 * x2
  noise <- rlogis(n) # always drawn, to keep the seeds in NEWS
  y <- if (numeric) z + rnorm(n) else cut_outcome(z + noise)
  if (method == "polr") {
    y <- as.ordered(y)
  }
  mis <- runif(n) < plogis(0.5 * x1)
  data <- data.frame(x1, x2, y)
  data$y[mis] <- NA

  vapply(
    c(with = TRUE, without = FALSE),
    function(bootstrap) {
      imp <- mice(
        data,
        method = c("", "", method),
        m = m,
        maxit = 1,
        print = FALSE,
        blots = list(y = list(bootstrap = bootstrap))
      )
      est <- vapply(
        seq_len(m),
        function(i) analyse(complete(imp, i), numeric),
        numeric(4)
      )
      vapply(
        c(mean = 1, slope = 2),
        function(k) {
          row <- 2 * k - 1
          p <- pool.scalar(est[row, ], est[row + 1, ]^2, n = n, k = k)
          c(est = p$qbar, between = p$b, total = p$t, df = p$df)
        },
        numeric(4)
      )
    },
    matrix(0, 4, 2)
  )
}

# population values of the mean and the slope
truth <- function(numeric, size = 2e6) {
  if (numeric) {
    return(c(0, 1))
  }
  set.seed(9)
  x1 <- rnorm(size)
  x2 <- rnorm(size)
  a <- x1 + 0.5 * x2 + rlogis(size) < -1
  c(mean(a), mean(x1[a]) - mean(x1[!a]))
}

results <- do.call(
  rbind,
  lapply(names(conditions), function(label) {
    numeric <- label == "cart (numeric)"
    sims <- future_lapply(
      seq_len(nsim),
      simulate,
      method = conditions[[label]],
      numeric = numeric,
      future.seed = TRUE
    )
    stopifnot(vapply(sims, is.numeric, logical(1)))
    sims <- simplify2array(sims) # statistic, estimand, bootstrap, replication
    true <- truth(numeric)
    grid <- expand.grid(
      bootstrap = c("without", "with"),
      estimand = c("mean", "slope"),
      stringsAsFactors = FALSE
    )
    do.call(
      rbind,
      lapply(seq_len(nrow(grid)), function(i) {
        e <- grid$estimand[i]
        s <- sims[, e, grid$bootstrap[i], ]
        bias <- s["est", ] - true[match(e, c("mean", "slope"))]
        half <- qt(0.975, s["df", ]) * sqrt(s["total", ])
        data.frame(
          method = label,
          estimand = e,
          bootstrap = grid$bootstrap[i],
          bias = mean(bias),
          se.ratio = sqrt(mean(s["total", ])) / sd(s["est", ]),
          between = mean(s["between", ]),
          coverage = mean(abs(bias) <= half)
        )
      })
    )
  })
)

# se.ratio: estimated standard error relative to the actual standard deviation
# of the estimates, should be close to 1
print(results, digits = 3, row.names = FALSE)

# table in NEWS.md
cat(
  "\n| Method | Mean, without | Mean, with | Slope, without | Slope, with |\n"
)
cat("|---|---:|---:|---:|---:|\n")
for (label in names(conditions)) {
  cvg <- results$coverage[results$method == label]
  cat("|", label, "|", paste(sprintf("%.3f", cvg), collapse = " | "), "|\n")
}
