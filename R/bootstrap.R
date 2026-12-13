# Bootstrap the observed cases of an augmented categorical outcome
#
# Draws a bootstrap sample of the observed cases, expressed as case weights.
# The weight of an observed case is the number of times it is sampled
# (0, 1, 2, ...). The augmented records of White, Daniel & Royston (2010) act
# as a prior. They are calculated from the original data, are not resampled,
# and keep their weight. Every observed category thus remains in the data.
#
# Without predictors, augment() adds no records. In that case, we add one
# record per observed category, with a total weight of 1, the limit of
# the total weight p + 1 at p = 0.
#
# aug: list produced by augment()
# ry:  logical vector with observed cases, before augmentation
#
# Returns `aug` with updated weights `w`. Cases with w == 0 should not be
# included into the fit.
bootstrap.augmented <- function(aug, ry) {
  if (ncol(aug$x) == 0L) {
    aug <- augment.intercept(aug)
  }
  obs <- which(ry)
  n1 <- length(obs)
  aug$w[obs] <- tabulate(sample.int(n1, n1, replace = TRUE), nbins = n1)
  aug
}

# add one record per observed category to data without predictors
augment.intercept <- function(aug) {
  y <- as.factor(aug$y)
  cats <- levels(y)[tabulate(y[aug$ry], nbins = nlevels(y)) > 0]
  k <- length(cats)
  list(
    y = factor(
      c(as.character(y), cats),
      levels = levels(y),
      ordered = is.ordered(y)
    ),
    ry = c(aug$ry, rep.int(TRUE, k)),
    x = matrix(0, nrow = length(y) + k, ncol = 0L),
    w = c(aug$w, rep.int(1 / k, k)),
    wy = c(aug$wy, rep.int(FALSE, k))
  )
}

# Draw categories from class probabilities
#
# post: class probabilities, as returned by predict(..., type = "probs"). This
#       is a matrix with one row per case, but it is a vector for two
#       categories (the probabilities of the second category) or for one case.
# lev:  labels of the categories in the fitted model
# un:   uniform draws, one per case
draw.categories <- function(post, lev, un) {
  if (!is.matrix(post)) {
    post <- if (length(lev) == 2L) {
      cbind(1 - post, post)
    } else {
      matrix(post, nrow = 1L)
    }
  }
  cum <- t(apply(post, 1, cumsum))
  idx <- 1 + rowSums(un > cum[, -ncol(cum), drop = FALSE])
  lev[idx]
}
