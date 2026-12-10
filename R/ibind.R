#' Enlarge number of imputations by combining \code{mids} objects
#'
#' This function combines two \code{mids} objects \code{x} and \code{y} into a
#' single \code{mids} object, with the objective of increasing the number of
#' imputed data sets. If the number of imputations in \code{x} and \code{y} are
#' \code{m(x)} and \code{m(y)}, then the combined object will have
#' \code{m(x)+m(y)} imputations.
#'
#' The two \code{mids} objects are required to
#' have the same underlying multiple imputation model and should
#' be fitted on the same data.
#'
#' @param x A \code{mids} object.
#' @param y A \code{mids} object.
#' @return An S3 object of class \code{mids}
#' @author Karin Groothuis-Oudshoorn, Stef van Buuren
#' @seealso \code{\link[=mids-class]{mids}}
#' @keywords manip
#' @examples
#' data(nhanes)
#' imp1 <- mice(nhanes, m = 1, maxit = 2, print = FALSE)
#' imp1$m
#'
#' imp2 <- mice(nhanes, m = 3, maxit = 3, print = FALSE)
#' imp2$m
#'
#' imp12 <- ibind(imp1, imp2)
#' imp12$m
#' plot(imp12)
#' @export
ibind <- function(x, y) {
  call <- match.call()
  call <- c(x$call, call)

  if (!is.mids(y) && !is.mids(x)) {
    stop("Arguments `x` and `y` not of class `mids`")
  }
  check.not.compact(x, y)
  if (!identical(get.tasks(x), get.tasks(y))) {
    stop("Differences detected between `x$tasks` and `y$tasks`")
  }
  if (!identical(is.na(x$data), is.na(y$data))) {
    stop("Differences detected in the missing data pattern")
  }
  if (!identical(x$data[!is.na(x$data)], y$data[!is.na(y$data)])) {
    stop("Differences detected in the observed data")
  }
  if (!identical(x$where, y$where)) {
    stop("Differences detected between `x$where` and `y$where`")
  }
  if (!identical(x$blocks, y$blocks)) {
    stop("Differences detected between `x$blocks` and `y$blocks`")
  }
  if (!identical(x$method, y$method)) {
    stop("Differences detected between `x$method` and `y$method`")
  }
  if (!identical(x$predictorMatrix, y$predictorMatrix)) {
    stop(
      "Differences detected between `x$predictorMatrix` and `y$predictorMatrix`"
    )
  }
  if (!identical(x$visitSequence, y$visitSequence)) {
    stop("Differences detected between `x$visitSequence` and `y$visitSequence`")
  }
  if (!identical(x$post, y$post)) {
    stop("Differences detected between `x$post` and `y$post`")
  }
  if (!identical(x$blots, y$blots)) {
    stop("Differences detected between `x$blots` and `y$blots`")
  }
  if (!identical(x$ignore, y$ignore)) {
    stop("Differences detected between `x$ignore` and `y$ignore`")
  }
  visitSequence <- x$visitSequence
  imp <- vector("list", ncol(x$data))
  names(imp) <- names(x$data)
  for (j in names(imp)) {
    imp[[j]] <- cbind(x$imp[[j]], y$imp[[j]])
  }

  m <- (x$m + y$m)
  iteration <- max(x$iteration, y$iteration)

  chainMean <- chainVar <- initialize.chain(names(x$data), iteration, m)
  for (j in seq_len(x$m)) {
    chainMean[, seq_len(x$iteration), j] <- x$chainMean[,, j]
    chainVar[, seq_len(x$iteration), j] <- x$chainVar[,, j]
  }
  for (j in seq_len(y$m)) {
    chainMean[, seq_len(y$iteration), j + x$m] <- y$chainMean[,, j]
    chainVar[, seq_len(y$iteration), j + x$m] <- y$chainVar[,, j]
  }

  midsobj <- mids(
    data = x$data,
    imp = imp,
    m = m,
    where = x$where,
    blocks = x$blocks,
    call = call,
    nmis = x$nmis,
    method = x$method,
    predictorMatrix = x$predictorMatrix,
    visitSequence = visitSequence,
    formulas = x$formulas,
    calltype = x$calltype,
    post = x$post,
    blots = x$blots,
    ignore = x$ignore,
    seed = x$seed,
    iteration = iteration,
    lastSeedValue = x$lastSeedValue,
    chainMean = chainMean,
    chainVar = chainVar,
    loggedEvents = x$loggedEvents,
    future = combine.future(x$future, y$future),
    chainSeed = if (!is.null(x$chainSeed) && !is.null(y$chainSeed)) {
      c(x$chainSeed, y$chainSeed)
    },
    cycleState = combine.cycleState(x, y),
    tasks = x$tasks,
    models = combine.models(x$models, y$models),
    store = store.type(x$tasks)
  )
  return(midsobj)
}


# Joins the models of the chains of x and y, for variables with models in
# both
combine.models <- function(x, y) {
  vars <- intersect(names(x), names(y))
  if (length(vars) > 0L) Map(c, x[vars], y[vars])
}

# Joins the states of the block methods of the chains of x and y. A block
# without a state in one of them gets empty states for its chains.
combine.cycleState <- function(x, y) {
  hs <- union(names(x$cycleState), names(y$cycleState))
  if (length(hs) == 0L) {
    return(NULL)
  }
  pad <- function(s, m) if (length(s) == m) s else vector("list", m)
  out <- list()
  for (h in hs) {
    out[[h]] <- c(pad(x$cycleState[[h]], x$m), pad(y$cycleState[[h]], y$m))
  }
  out
}
