#' Imputation by linear discriminant analysis
#'
#' Imputes univariate missing data using linear discriminant analysis
#'
#' @inheritParams mice.impute.pmm
#' @param bootstrap A logical indicating whether the model should be fitted to
#' a bootstrap sample of the observed cases, so that the imputations
#' incorporate the uncertainty of the model parameters. The default is
#' \code{TRUE}. The value \code{FALSE} fits the model to the observed cases, as
#' in \code{mice 3.20.3} and before. Use \code{blots} to set this argument for
#' one variable.
#' @param ... Other named arguments. Not used.
#' @return Vector with imputed data, of type factor, and of length
#' \code{sum(wy)}
#' @details Imputation of categorical response variables by linear discriminant analysis.
#' This function uses the Venables/Ripley functions \code{lda()} and
#' \code{predict.lda()} to compute posterior probabilities for each incomplete
#' case, and draws the imputations from this posterior.
#'
#' This function can be called from within the Gibbs sampler by specifying
#' \code{"lda"} in the \code{method} argument of \code{mice()}. This method is usually
#' faster and uses fewer resources than calling the function, but the statistical
#' properties may not be as good (Brand, 1999).
#' \code{\link{mice.impute.polyreg}}.
#'
#' The model is fitted to a bootstrap sample of the observed cases in order to
#' incorporate the uncertainty of the model parameters. The method draws a new
#' bootstrap sample if \code{lda()} fails, for example because a predictor is
#' constant within groups. After 25 failures, the model is fitted to
#' the observed cases.
#' @section Warning: A rare category can be absent from the bootstrap sample. The
#' category is then not imputed in that step of the algorithm. Method
#' \code{"polyreg"} does not have this problem.
#' @author Stef van Buuren, Karin Groothuis-Oudshoorn, 2000
#' @seealso \code{\link{mice}}, \code{\link{mice.impute.polyreg}},
#' \code{\link[MASS]{lda}}
#' @references Van Buuren, S., Groothuis-Oudshoorn, K. (2011). \code{mice}:
#' Multivariate Imputation by Chained Equations in \code{R}. \emph{Journal of
#' Statistical Software}, \bold{45}(3), 1-67.
#' \doi{10.18637/jss.v045.i03}
#'
#' Brand, J.P.L. (1999). Development, Implementation and Evaluation of Multiple
#' Imputation Strategies for the Statistical Analysis of Incomplete Data Sets.
#' Ph.D. Thesis, TNO Prevention and Health/Erasmus University Rotterdam. ISBN
#' 90-74479-08-1.
#'
#' Venables, W.N. & Ripley, B.D. (1997). Modern applied statistics with S-PLUS
#' (2nd ed). Springer, Berlin.
#' @family univariate imputation functions
#' @keywords datagen
#' @export
mice.impute.lda <- function(y, ry, x, wy = NULL, bootstrap = TRUE, ...) {
  install.on.demand("MASS", ...)
  if (is.null(wy)) {
    wy <- !ry
  }
  fy <- as.factor(y)

  obs <- which(ry)
  fit <- NULL
  if (bootstrap) {
    # redraw if lda() fails, e.g. if a predictor is constant within groups
    for (i in seq_len(25L)) {
      s <- obs[sample.int(length(obs), replace = TRUE)]
      fit <- tryCatch(
        MASS::lda(x[s, , drop = FALSE], factor(fy[s])),
        error = function(e) NULL
      )
      if (!is.null(fit)) break
    }
  }
  if (is.null(fit)) {
    fit <- MASS::lda(x, fy, subset = ry)
  }
  post <- predict(fit, x[wy, , drop = FALSE])$posterior
  un <- runif(sum(wy))
  draw.categories(post, colnames(post), un)
}
