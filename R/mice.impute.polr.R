#' Imputation of ordered data by polytomous regression
#'
#' Imputes missing data in a categorical variable using polytomous regression
#' @aliases mice.impute.polr
#' @inheritParams mice.impute.pmm
#' @param nnet.maxit Tuning parameter for \code{nnet()}.
#' @param nnet.trace Tuning parameter for \code{nnet()}.
#' @param nnet.MaxNWts Tuning parameter for \code{nnet()}.
#' @param polr.to.loggedEvents A logical indicating whether each fallback
#' to the \code{multinom()} function should be written to \code{loggedEvents}.
#' The default is \code{FALSE}.
#' @param bootstrap A logical indicating whether the model should be fitted to
#' a bootstrap sample of the observed cases, so that the imputations
#' incorporate the uncertainty of the model parameters. The default is
#' \code{TRUE}. The value \code{FALSE} fits the model to the observed cases, as
#' in \code{mice 3.20.3} and before. Use \code{blots} to set this argument for
#' one variable.
#' @return Vector with imputed data, same type as \code{y}, and of length
#' \code{sum(wy)}
#' @details
#' The function \code{mice.impute.polr()} imputes for ordered categorical response
#' variables by the proportional odds logistic regression (polr) model. The
#' function repeatedly applies logistic regression on the successive splits. The
#' model is also known as the cumulative link model.
#'
#' By default, ordered factors with more than two levels are imputed by
#' \code{mice.impute.polr}.
#'
#' The algorithm of \code{mice.impute.polr} uses the function \code{polr()} from
#' the \code{MASS} package.
#'
#' The model is fitted to a bootstrap sample of the observed cases in order to
#' incorporate the uncertainty of the model parameters.
#'
#' In order to avoid bias due to perfect prediction, the algorithm augments the
#' data according to the method of White, Daniel and Royston (2010). The
#' bootstrap resamples the observed cases only. The augmented records are
#' calculated from the original data and always take part in the fit, so a
#' rare category cannot disappear from the bootstrap sample.
#'
#' The call to \code{polr} might fail, usually because the data are very sparse.
#' In that case, \code{multinom} is tried as a fallback.
#' If the local flag \code{polr.to.loggedEvents} is set to TRUE,
#' a record is written
#' to the \code{loggedEvents} component of the \code{\link{mids}} object.
#' Use \code{mice(data, polr.to.loggedEvents = TRUE)} to set the flag.
#'
#' @note
#' In December 2019 Simon White alerted that the
#' \code{polr} could always fail silently. I can confirm this behaviour for
#' versions \code{mice 3.0.0 - mice 3.6.6}, so any method requests
#' for \code{polr} in these versions were in fact handled by \code{multinom}.
#' See \url{https://github.com/amices/mice/issues/206} for details.
#'
#' @author Stef van Buuren, Karin Groothuis-Oudshoorn, 2000-2010
#' @seealso \code{\link{mice}}, \code{\link[nnet]{multinom}},
#' \code{\link[MASS]{polr}}
#' @references
#'
#' Van Buuren, S., Groothuis-Oudshoorn, K. (2011). \code{mice}: Multivariate
#' Imputation by Chained Equations in \code{R}. \emph{Journal of Statistical
#' Software}, \bold{45}(3), 1-67. \doi{10.18637/jss.v045.i03}
#'
#' Brand, J.P.L. (1999) \emph{Development, implementation and evaluation of
#' multiple imputation strategies for the statistical analysis of incomplete
#' data sets.} Dissertation. Rotterdam: Erasmus University.
#'
#' White, I.R., Daniel, R. Royston, P. (2010). Avoiding bias due to perfect
#' prediction in multiple imputation of incomplete categorical variables.
#' \emph{Computational Statistics and Data Analysis}, 54, 2267-2275.
#'
#' Venables, W.N. & Ripley, B.D. (2002). \emph{Modern applied statistics with
#' S-Plus (4th ed)}. Springer, Berlin.
#' @family univariate imputation functions
#' @keywords datagen
#' @export
mice.impute.polr <- function(
  y,
  ry,
  x,
  wy = NULL,
  nnet.maxit = 100,
  nnet.trace = FALSE,
  nnet.MaxNWts = 1500,
  polr.to.loggedEvents = FALSE,
  bootstrap = TRUE,
  ...
) {
  if (is.null(wy)) {
    wy <- !ry
  }

  # augment data to evade issues with perfect prediction
  x <- as.matrix(x)
  aug <- augment(y, ry, x, wy)
  if (bootstrap) {
    aug <- bootstrap.augmented(aug, ry)
  }
  x <- aug$x
  y <- aug$y
  ry <- aug$ry
  wy <- aug$wy
  w <- aug$w
  fitted <- ry & w > 0
  xy <- cbind.data.frame(y = y, x = x)

  if (ncol(x) == 0L) {
    xy <- data.frame(xy, int = 1)
  }

  ## polr may fail on sparse data. We revert to multinom in such cases.
  ## polr cannot predict without predictors, multinom is then equivalent.
  fit <- NULL
  if (ncol(x) > 0L) {
    fit <- try(
      suppressWarnings(MASS::polr(
        formula(xy),
        data = xy[fitted, , drop = FALSE],
        weights = w[fitted],
        control = list(...)
      )),
      silent = TRUE
    )
  }
  if (is.null(fit) || inherits(fit, "try-error")) {
    if (polr.to.loggedEvents && !is.null(fit)) {
      updateLog(out = "polr falls back to multinom", frame = 6)
    }
    fit <- nnet::multinom(
      formula(xy),
      data = xy[fitted, , drop = FALSE],
      weights = w[fitted],
      maxit = nnet.maxit,
      trace = nnet.trace,
      MaxNWts = nnet.MaxNWts,
      ...
    )
  }
  post <- predict(fit, xy[wy, , drop = FALSE], type = "probs")
  un <- runif(sum(wy))
  draw.categories(post, fit$lev, un)
}
