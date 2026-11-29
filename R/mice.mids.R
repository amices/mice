#' Multivariate Imputation by Chained Equations (Iteration Step)
#'
#' Takes a \code{mids} object, performs \code{maxit} iterations and
#' produces a new object of class \code{"mids"}.
#'
#' @details
#' This function enables the user to split up the computations of the Gibbs
#' sampler into smaller parts. This is useful for the following reasons:
#'
#' \itemize{
#'    \item To add a few extra iteration to an existing solution.
#'    \item If RAM memory is exhausted. Returning to prompt/session
#'    level may alleviate such problems.
#'    \item To customize convergence statistics at specific points, e.g.,
#'    after every \code{maxit} iterations to monitor convergence.
#' }
#'
#' The imputation model itself is specified in the \code{\link{mice}()} function
#' and cannot be changed in \code{mice.mids()}. The state of the random
#' generator is saved with the \code{mids} object. This ensures that the
#' imputations are reproducible.
#'
#' By default, \code{mice.mids()} continues in the same way as the object
#' was created: an object made with \code{future = TRUE} continues as
#' futures on the current plan, and other objects continue with the classic
#' sequential sampler. In both cases, the result is identical to that of a
#' single call with all iterations. For an object made with
#' \code{future = TRUE}, this works because the object stores the state of
#' the random number stream of each chain (\code{chainSeed}).
#'
#' It is possible to switch: \code{future = TRUE} continues a sequential
#' object as futures, and \code{future = FALSE} continues a future object
#' with the classic sampler, e.g. to see the iteration history or to debug
#' an imputation method. The result is reproducible, but differs from a
#' single call with all iterations, as the random numbers come from
#' different streams.
#'
#' @param obj An object of class \code{mids}, typically produces by a previous
#' call to \code{mice()} or \code{mice.mids()}
#' @param newdata An optional \code{data.frame} for which multiple imputations
#' are generated according to the model in \code{obj}. The imputation
#' methods are taken from \code{obj}. A variable without missing values in
#' the training data has method \code{""} in \code{obj}. If \code{newdata}
#' has missing values in such a variable, \code{mice.mids()} assigns the
#' default method for its type (see \code{\link{make.method}()}), and says
#' so in a message. A method \code{""} that the user set for a variable
#' with missing training data is kept, so these values stay \code{NA}.
#' @param maxit The number of additional Gibbs sampling iterations. The
#' default is 1.
#' @param print Logical. If \code{TRUE} (default), diagnostic information
#' during the Gibbs sampling iterations is written to the console. See
#' \code{\link{mice}()}.
#' @param printFlag Legacy name of \code{print}, kept for backward
#' compatibility. If given, it takes precedence over \code{print}.
#' @param future Logical. If \code{TRUE}, the chains are run as futures on
#' the current \pkg{future} plan, as in \code{mice(future = TRUE)}. The
#' default continues in the mode in which \code{obj} was created. See
#' Details.
#' @param \dots Named arguments that are passed down to the univariate imputation
#' functions.
#' @return \code{mice.mids} returns an object of class \code{"mids"}.
#' @seealso \code{\link{complete}}, \code{\link{mice}}, \code{\link{set.seed}},
#' \code{\link{mids}}
#' @aliases mice.mids
#' @keywords iteration
#' @examples
#' imp1 <- mice(nhanes, maxit = 1, seed = 123)
#' imp2 <- mice.mids(imp1)
#'
#' # yields the same result as
#' imp <- mice(nhanes, maxit = 2, seed = 123)
#'
#' # verification
#' identical(imp$imp, imp2$imp)
#'
#' \dontrun{
#' # the same holds for chains run as futures
#' future::plan(future::multisession, workers = 2)
#' imp1 <- mice(nhanes, maxit = 1, seed = 123, future = TRUE)
#' imp2 <- mice.mids(imp1)
#' imp <- mice(nhanes, maxit = 2, seed = 123, future = TRUE)
#' identical(imp$imp, imp2$imp)
#' future::plan(future::sequential)
#' }
#' #
#' @export
mice.mids <- function(
  obj,
  newdata = NULL,
  maxit = 1,
  print = getOption("mice.print", getOption("mice.printFlag", TRUE)),
  future = !is.null(obj$future) || isTRUE(obj$parallel),
  ...,
  printFlag = print
) {
  if (!is.mids(obj)) {
    stop("Object should be of type mids.")
  }
  check.removed(future, ...)
  future <- isTRUE(future)
  # objects from mice 3.19.13 and 3.19.14 store a logical field parallel
  was.future <- !is.null(obj$future) || isTRUE(obj$parallel)

  # Set seed to last seed after previous imputation
  assign(".Random.seed", obj$lastSeedValue, pos = 1)

  # obj contains training data, newdata contains test data
  # overwrite obj with combined obj + imp.newdata
  if (!is.null(newdata)) {
    ignore <- rep(FALSE, nrow(obj$data))
    if (!is.null(obj$ignore)) {
      ignore <- obj$ignore
    }

    newdata <- check.newdata(newdata, obj$data)
    obj <- fill.method.newdata(obj, newdata)
    imp.newdata <- mice(
      newdata,
      m = obj$m,
      blocks = obj$blocks,
      method = obj$method,
      maxit = 0,
      remove.collinear = FALSE,
      remove.constant = FALSE
    )
    obj <- withCallingHandlers(
      rbind.mids(obj, imp.newdata),
      warning = function(w) {
        if (grepl("iterations differ", w$message)) {
          # Catch warnings concerning iterations, these differ by design
          invokeRestart("muffleWarning")
        }
      }
    )

    # ignore newdata for model building, but do impute
    obj$ignore <- c(ignore, rep(TRUE, nrow(newdata)))
  }

  if (maxit < 1) {
    return(obj)
  }

  loggedEvents <- obj$loggedEvents
  .mice.state <- list(
    it = 0,
    im = 0,
    co = 0,
    dep = "",
    meth = "",
    log = !is.null(loggedEvents)
  )
  if (is.null(loggedEvents)) {
    loggedEvents <- data.frame(
      it = 0,
      im = 0,
      co = 0,
      dep = "",
      meth = "",
      out = ""
    )
  }

  # Initialize local variables
  call <- match.call()
  imp <- obj$imp
  where <- obj$where
  if (is.null(where)) {
    where <- is.na(obj$data)
  }
  blocks <- obj$blocks
  if (is.null(blocks)) {
    blocks <- make.blocks(obj$data)
  }

  ## OK. Iterate.
  sumIt <- obj$iteration + maxit
  from <- obj$iteration + 1
  to <- from + maxit - 1
  progress <- make.progress(obj$m * maxit)
  # continue the random number streams of the chains, if available
  chain.seed <- NULL
  if (future) {
    check.future()
    if (was.future && length(obj$chainSeed) == obj$m) {
      chain.seed <- obj$chainSeed
    }
  }
  # sampler() looks up .mice.state in its caller, so it is called directly
  sampler.fun <- if (future) {
    function(...) sampler.future(..., chain.seed = chain.seed)
  } else {
    sampler
  }
  q <- sampler.fun(
    data = obj$data,
    m = obj$m,
    ignore = obj$ignore,
    where = where,
    imp = imp,
    blocks = blocks,
    method = obj$method,
    visitSequence = obj$visitSequence,
    predictorMatrix = obj$predictorMatrix,
    formulas = obj$formulas,
    calltype = obj$calltype,
    blots = obj$blots,
    post = obj$post,
    fromto = c(from, to),
    printFlag = printFlag,
    ...,
    progress = progress,
    cycle.states = obj$cycleState
  )

  imp <- q$imp

  ## combine with previous chainMean and chainVar
  vnames <- unique(unlist(obj$blocks))
  nvis <- length(vnames)
  if (!is.null(obj$chainMean)) {
    chainMean <- chainVar <- array(
      0,
      dim = c(nvis, to, obj$m),
      dimnames = list(
        vnames,
        seq_len(to),
        paste("Chain", seq_len(obj$m))
      )
    )
    for (j in seq_len(nvis)) {
      if (obj$iteration == 0) {
        chainMean[j, , ] <- q$chainMean[j, , ]
        chainVar[j, , ] <- q$chainVar[j, , ]
      } else {
        chainMean[j, seq_len(obj$iteration), ] <- obj$chainMean[j, , ]
        chainVar[j, seq_len(obj$iteration), ] <- obj$chainVar[j, , ]
        chainMean[j, from:to, ] <- q$chainMean[j, , ]
        chainVar[j, from:to, ] <- q$chainVar[j, , ]
      }
    }
  } else {
    chainMean <- chainVar <- NULL
  }

  # append events logged by the chains
  if (future && !is.null(q$loggedEvents)) {
    if (.mice.state$log) {
      loggedEvents <- rbind(loggedEvents, q$loggedEvents)
    } else {
      loggedEvents <- q$loggedEvents
    }
    .mice.state$log <- TRUE
  }
  if (!.mice.state$log) {
    loggedEvents <- NULL
  }
  if (.mice.state$log) {
    row.names(loggedEvents) <- seq_len(nrow(loggedEvents))
  }

  ## save, and return
  midsobj <- mids(
    data = obj$data,
    imp = imp,
    m = obj$m,
    where = where,
    blocks = obj$blocks,
    call = call,
    nmis = obj$nmis,
    method = obj$method,
    predictorMatrix = obj$predictorMatrix,
    visitSequence = obj$visitSequence,
    formulas = obj$formulas,
    calltype = obj$calltype,
    post = obj$post,
    blots = obj$blots,
    ignore = obj$ignore,
    seed = obj$seed,
    iteration = sumIt,
    lastSeedValue = get(
      ".Random.seed",
      envir = globalenv(),
      mode = "integer",
      inherits = FALSE
    ),
    chainMean = chainMean,
    chainVar = chainVar,
    loggedEvents = loggedEvents,
    future = q$future,
    chainSeed = if (future) q$chainSeed,
    cycleState = q$cycleState
  )

  if (!is.null(newdata)) {
    include <- c(
      rep(FALSE, nrow(midsobj$data) - nrow(newdata)),
      rep(TRUE, nrow(newdata))
    )
    midsobj <- filter(midsobj, include)
  }

  return(midsobj)
}

# Blocks without missing values in the training data get method "" in
# mice(). If newdata has missing values in such a block, assign the
# default method for its type, so that these values are imputed by the
# trained model instead of remaining NA. A method "" for a block with
# missing training data was chosen by the user and is kept.
fill.method.newdata <- function(obj, newdata) {
  blocks <- obj$blocks
  method <- obj$method[names(blocks)]
  vars <- intersect(colnames(newdata), colnames(obj$data))
  wnew <- matrix(
    FALSE,
    nrow = nrow(newdata),
    ncol = ncol(obj$data),
    dimnames = list(NULL, colnames(obj$data))
  )
  wnew[, vars] <- is.na(newdata[, vars, drop = FALSE])
  fill <- method == "" &
    nimp(obj$where, blocks) == 0L &
    nimp(wnew, blocks) > 0L
  if (!any(fill)) {
    return(obj)
  }
  fill <- names(blocks)[fill]
  wall <- matrix(
    TRUE,
    nrow = nrow(obj$data),
    ncol = ncol(obj$data),
    dimnames = list(NULL, colnames(obj$data))
  )
  obj$method[fill] <- make.method(
    data = obj$data,
    where = wall,
    blocks = blocks[fill]
  )
  obj$visitSequence <- c(obj$visitSequence, setdiff(fill, obj$visitSequence))
  message(
    "`newdata` has missing values in ",
    paste0("`", fill, "`", collapse = ", "),
    ", which had no missing values in the training data. Imputing by ",
    paste0("\"", obj$method[fill], "\"", collapse = ", "),
    "."
  )
  obj
}
