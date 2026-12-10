# The sampler controls the actual Gibbs sampling iteration scheme.
# This function is called by mice and mice.mids
sampler <- function(
  data,
  m,
  ignore,
  where,
  imp,
  blocks,
  method,
  visitSequence,
  predictorMatrix,
  formulas,
  calltype,
  blots,
  post,
  fromto,
  printFlag,
  ...,
  progress = NULL,
  chain.id = seq_len(m),
  post.globals = NULL,
  cycle.states = NULL,
  tasks = NULL,
  models = NULL
) {
  # objects used by post, sent along to a parallel worker
  for (nm in names(post.globals)) {
    assign(nm, post.globals[[nm]])
  }
  from <- fromto[1]
  to <- fromto[2]
  maxit <- to - from + 1
  r <- !is.na(data)
  nimp <- nimp(where, blocks)

  # variables to train or fill, and the columns with the original types
  # (the sampler may change the type, e.g. logical into numeric)
  trained <- names(tasks)[tasks == "train"]
  filled <- names(tasks)[tasks == "fill"]
  data0 <- data[, trained, drop = FALSE]

  # state of block methods with a cycleState argument, one per block and
  # chain, continued from cycle.states if given (e.g. by mice.mids)
  cycle.states <- init.cycle.states(cycle.states, method, visitSequence, m)
  fails.start <- lapply(cycle.states, function(s) lapply(s, fail.counts))

  # set up array for convergence checking
  chainMean <- chainVar <- initialize.chain(names(data), maxit, m)

  ## THE MAIN LOOP: GIBBS SAMPLER ##
  if (maxit < 1) {
    iteration <- 0
  }
  if (maxit >= 1) {
    if (printFlag) {
      cat("\n iter imp variable")
    }
    for (k in from:to) {
      # begin k loop : main iteration loop
      iteration <- k
      for (i in seq_len(m)) {
        # begin i loop: repeated imputation loop
        # i indexes the columns of imp; chain is the imputation number,
        # also on parallel workers, where m = 1 and thus i = 1
        chain <- chain.id[i]
        if (printFlag) {
          cat("\n ", iteration, " ", i)
        }

        # prepare the i'th imputation
        # do not overwrite any observed data
        for (h in visitSequence) {
          for (j in blocks[[h]]) {
            y <- data[, j]
            ry <- r[, j]
            wy <- where[, j]
            data[(!ry) & wy, j] <- imp[[j]][(!ry)[wy], i]
          }
        }

        # impute block-by-block
        for (h in visitSequence) {
          ct <- calltype[[h]]
          b <- blocks[[h]]
          if (ct == "formula") {
            ff <- formulas[[h]]
          } else {
            ff <- NULL
          }
          pred <- predictorMatrix[h, ]
          user <- blots[[h]]

          # univariate/multivariate logic
          theMethod <- method[h]
          # train models also if there are no cells to impute
          empt <- theMethod == "" ||
            (nimp[[h]] == 0L && !any(b %in% trained))
          univ <- !empt &&
            !is.passive(theMethod) &&
            !handles.format(paste0("mice.impute.", theMethod))
          mult <- !empt &&
            !is.passive(theMethod) &&
            handles.format(paste0("mice.impute.", theMethod))
          pass <- !empt && is.passive(theMethod) && length(blocks[[h]]) == 1
          if (printFlag & !empt) {
            cat(" ", b)
          }

          ## store current state
          oldstate <- get(".mice.state", pos = parent.frame())
          newstate <- list(
            it = k,
            im = i,
            dep = h,
            meth = theMethod,
            log = oldstate$log
          )
          assign(".mice.state", newstate, pos = parent.frame(), inherits = TRUE)

          # add the iteration, chain and variable to errors
          dep <- h
          in.post <- FALSE
          withCallingHandlers(
            {
              # (repeated) univariate imputation - pred method
              if (univ) {
                for (j in b) {
                  dep <- j
                  in.post <- FALSE
                  task <- if (j %in% trained) {
                    "train"
                  } else if (j %in% filled) {
                    "fill"
                  } else {
                    "impute"
                  }
                  imp[[j]][, i] <-
                    sampler.univ(
                      data = data,
                      r = r,
                      where = where,
                      pred = pred,
                      formula = ff,
                      method = theMethod,
                      yname = j,
                      k = k,
                      ct = ct,
                      user = user,
                      ignore = ignore,
                      ...,
                      task = task,
                      model = if (task != "impute") get.model(models, j, chain),
                      y0 = data0[[j]]
                    )

                  data[(!r[, j]) & where[, j], j] <-
                    imp[[j]][(!r[, j])[where[, j]], i]

                  # optional post-processing
                  cmd <- post[j]
                  if (cmd != "") {
                    in.post <- TRUE
                    eval(parse(text = cmd))
                    data[(!r[, j]) & where[, j], j] <-
                      imp[[j]][(!r[, j])[where[, j]], i]
                  }
                }
              }

              # multivariate imputation - pred and formula
              if (mult) {
                fm <- impute.fun(paste("mice.impute", theMethod, sep = "."))
                fargs <- block.formals(fm)

                # a method with an r argument gets the completed data and
                # r; other methods get the block's missing cells as NA
                has.r <- "r" %in% fargs
                if (!has.r) {
                  mis <- !r
                  mis[, setdiff(colnames(data), b)] <- FALSE
                  data[mis] <- NA
                }

                if (ct == "formula") {
                  args <- list(data = data, formula = ff)
                } else if (ct == "pred") {
                  # the variables in the block are targets, also when
                  # make.predictorMatrix() set a single-variable block
                  # named after its variable to 0 (#379)
                  type <- pred
                  type[b][type[b] == 0] <- 1
                  args <- list(data = data, type = type)
                } else {
                  stop("Cannot call function of type ", ct, call. = FALSE)
                }
                if (has.r) {
                  args$r <- r
                  if ("where" %in% fargs) {
                    args$where <- where
                  }
                  if ("ignore" %in% fargs) {
                    args$ignore <- ignore
                  }
                }
                if ("block" %in% fargs) {
                  args$block <- b
                }
                has.state <- "cycleState" %in% fargs
                if (has.state) {
                  args["cycleState"] <- list(cycle.states[[h]][[i]])
                }
                clash <- intersect(names(user), c(names(args), "format"))
                if (length(clash) > 0L) {
                  stop(
                    "blots for block '",
                    h,
                    "' cannot set argument(s) set by mice: ",
                    paste(clash, collapse = ", "),
                    call. = FALSE
                  )
                }
                imputes <- do.call(fm, args = c(args, user, list(...)))

                if (is.null(imputes)) {
                  stop("No imputations from ", theMethod, h, call. = FALSE)
                }
                if (has.state) {
                  cycle.states[[h]][i] <- list(attr(imputes, "cycleState"))
                  attr(imputes, "cycleState") <- NULL
                }
                for (j in names(imputes)) {
                  imp[[j]][, i] <- imputes[[j]]
                  data[!r[, j], j] <- imp[[j]][, i]
                }
              }

              # passive imputation
              # applies to all rows, so no ignore needed
              if (pass) {
                for (j in b) {
                  wy <- where[, j]
                  ry <- r[, j]
                  imp[[j]][, i] <- model.frame(
                    as.formula(theMethod),
                    data[wy, ],
                    na.action = na.pass
                  )
                  data[(!ry) & wy, j] <- imp[[j]][(!ry)[wy], i]
                }
              }
            },
            error = function(e) {
              sampler.error(e, k, chain, dep, theMethod, in.post)
            }
          )
        } # end h loop (blocks)

        # report progress, e.g. through progressr
        if (!is.null(progress)) {
          progress(k, i)
        }
      } # end i loop (imputation number)

      # store means and sd of m imputes
      k2 <- k - from + 1L
      if (length(visitSequence) > 0L) {
        for (h in visitSequence) {
          for (j in blocks[[h]]) {
            if (!is.factor(data[, j]) && !is.character(data[, j])) {
              ij <- imp[[j]]
              if (is.time(data[, j])) {
                ij[] <- lapply(ij, as.numeric)
              }
              chainVar[j, k2, ] <- apply(ij, 2L, var, na.rm = TRUE)
              chainMean[j, k2, ] <- colMeans(as.matrix(ij), na.rm = TRUE)
            }
            if (is.factor(data[, j])) {
              for (mm in seq_len(m)) {
                nc <- as.integer(factor(
                  imp[[j]][, mm],
                  levels = levels(data[, j])
                ))
                chainVar[j, k2, mm] <- var(nc, na.rm = TRUE)
                chainMean[j, k2, mm] <- mean(nc, na.rm = TRUE)
              }
            }
          }
        }
      }
    } # end main iteration

    # log the failures that block methods counted during this call
    for (i in seq_len(m)) {
      for (h in names(cycle.states)) {
        fails <- fail.counts(cycle.states[[h]][[i]]) - fails.start[[h]][[i]]
        out <- fail.counts.message(fails)
        if (length(out) == 0L) {
          next
        }
        oldstate <- get(".mice.state", pos = parent.frame())
        newstate <- list(
          it = to,
          im = chain.id[i],
          dep = h,
          meth = method[[h]],
          log = oldstate$log
        )
        assign(".mice.state", newstate, pos = parent.frame(), inherits = TRUE)
        for (o in out) {
          updateLog(out = o)
        }
      }
    }

    if (printFlag) {
      r <- get("loggedEvents", parent.frame(1))
      ridge.used <- any(grepl("A ridge penalty", r$out))
      if (ridge.used) {
        cat("\n * Please inspect the loggedEvents \n")
      } else {
        cat("\n")
      }
    }
  }
  list(
    iteration = maxit,
    imp = imp,
    chainMean = chainMean,
    chainVar = chainVar,
    cycleState = if (length(cycle.states) > 0L) cycle.states
  )
}


# Names of the formal arguments of block method fm, a function or the
# name of one
block.formals <- function(fm) {
  if (is.character(fm)) {
    fm <- get(fm)
  }
  names(formals(fm))
}


# Returns a list with, for each block in visitSequence whose method has a
# cycleState argument, a list of m states. The states are taken from
# cycle.states where present, and are NULL otherwise.
init.cycle.states <- function(cycle.states, method, visitSequence, m) {
  out <- list()
  for (h in unique(visitSequence)) {
    meth <- method[[h]]
    if (meth == "" || is.passive(meth)) {
      next
    }
    fn <- paste0("mice.impute.", meth)
    if (!handles.format(fn)) {
      next
    }
    if (!"cycleState" %in% block.formals(impute.fun(fn))) {
      next
    }
    s <- cycle.states[[h]]
    if (length(s) != m) {
      s <- vector("list", m)
    }
    out[[h]] <- s
  }
  out
}


# Failure counts recorded in a cycle state, zero if absent. rjdraws is the
# number of draws by rejection sampling, counted by mice.impute.smc()
fail.counts <- function(state) {
  count <- function(x) if (is.null(x)) 0 else x
  c(
    rj = count(state$rjFailCount),
    rjdraws = count(state$rjDrawCount),
    flexsurv = count(state$flexsurvFailCount)
  )
}


# Messages for the loggedEvents about failure counts. The rejection
# sampling failures are given as a percentage of the draws, if known, and
# the advice to increase rjlimit only if that is more than 1 percent.
fail.counts.message <- function(fails) {
  out <- character(0)
  rj <- fails[["rj"]]
  if (rj > 0) {
    draws <- if ("rjdraws" %in% names(fails)) fails[["rjdraws"]] else 0
    pct <- if (draws > 0) 100 * rj / draws else NA
    out <- c(
      out,
      paste0(
        rj,
        " rejection sampling failure",
        if (rj > 1) "s",
        if (!is.na(pct)) {
          paste0(" (", format(signif(pct, 2), scientific = FALSE), "%)")
        },
        if (is.na(pct) || pct > 1) "; increase rjlimit"
      )
    )
  }
  if (fails[["flexsurv"]] > 0) {
    out <- c(
      out,
      paste0(
        fails[["flexsurv"]],
        " flexsurv fit failure",
        if (fails[["flexsurv"]] > 1) "s"
      )
    )
  }
  out
}


sampler.univ <- function(
  data,
  r,
  where,
  pred,
  formula,
  method,
  yname,
  k,
  ct = "pred",
  user,
  ignore,
  ...,
  task = "impute",
  model = NULL,
  y0 = NULL
) {
  j <- yname[1L]

  if (task != "impute") {
    # the name of a logical predictor in the model matrix should not
    # depend on whether the sampler already changed it into a number
    lgl <- vapply(data, is.logical, logical(1))
    data[lgl] <- lapply(data[lgl], as.numeric)
  }
  if (task == "fill") {
    # use the stored formula
    ct <- "formula"
    formula <- as.formula(model$formula)
  }

  fclust <- character(0)
  if (ct == "pred") {
    vars <- colnames(data)[pred != 0]
    # a factor cluster variable enters x as integer codes (#657)
    fclust <- vars[
      pred[vars] == -2 & vapply(data[vars], is.factor, logical(1))
    ]
    fclust <- setdiff(fclust, j)
    xnames <- setdiff(vars, c(j, fclust))
    if (length(xnames) > 0L) {
      formula <- reformulate(backticks(xnames), response = backticks(j))
      formula <- update(formula, ". ~ . ")
    } else {
      formula <- as.formula(paste0(j, " ~ 1"))
    }
  }

  if (ct == "formula" && task != "fill") {
    # move terms other than j from lhs to rhs
    ymove <- setdiff(lhs(formula), j)
    formula <- update(formula, paste(j, " ~ . "))
    if (length(ymove) > 0L) {
      formula <- update(
        formula,
        paste("~ . + ", paste(backticks(ymove), collapse = "+"))
      )
    }
  }

  # get the model matrix
  x <- obtain.design(data, formula)

  # expand pred vector to model matrix, remove intercept
  if (ct == "pred") {
    type <- pred[labels(terms(formula))][attr(x, "assign")]
    x <- x[, -1L, drop = FALSE]
    names(type) <- colnames(x)
    # codes from the whole column, so they are the same for all rows
    for (v in fclust) {
      x <- cbind(x, as.integer(factor(data[[v]])))
      colnames(x)[ncol(x)] <- v
      type <- c(type, stats::setNames(-2, v))
    }
  }
  if (ct == "formula") {
    x <- x[, -1L, drop = FALSE]
    type <- rep(1L, length = ncol(x))
    names(type) <- colnames(x)
  }

  # define y, ry and wy
  y <- data[, j]
  ry <- complete.cases(x, y) & r[, j] & !ignore
  wy <- complete.cases(x) & where[, j]

  # nothing to impute
  if (all(!wy) && task != "train") {
    return(numeric(0))
  }

  cc <- wy[where[, j]]
  if (task == "fill") {
    # use the predictors of the model, also if constant in the new data
    x <- select.model.x(model, x, j)
    type <- rep(1L, ncol(x))
    names(type) <- colnames(x)
  } else {
    if (k == 1L) {
      check.df(x, y, ry)
    }

    # remove linear dependencies
    keep <- remove.lindep(x, y, ry, ...)
    x <- x[, keep, drop = FALSE]
    type <- type[keep]
  }
  if (ncol(x) != length(type)) {
    stop("Internal error: length(type) != number of predictors")
  }

  # here we go
  f <- impute.fun(paste("mice.impute", method, sep = "."))
  imputes <- data[wy, j]
  imputes[!cc] <- NA

  ytime <- if (is.time(y)) y else NULL
  if (!is.null(ytime)) {
    y <- as.numeric(y)
  }
  args <- c(list(y = y, ry = ry, x = x, wy = wy, type = type), user, list(...))
  if (task == "train") {
    store.model.data(model, y0, x, formula)
  }
  if (task != "impute") {
    # other methods need not have these arguments
    args <- c(args, list(task = task, model = model))
  }
  out <- do.call(f, args = args)
  if (!is.null(ytime)) {
    out <- restore.time(out, ytime)
  }
  imputes[cc] <- out
  imputes
}


# Adds the iteration, imputation, variable and method to an error raised
# during the Gibbs sampler, and resignals it as a `mice_sampler_error`.
# The original condition is kept in the `parent` field.
sampler.error <- function(e, iteration, imputation, variable, method, post) {
  if (inherits(e, "mice_sampler_error")) {
    return(invisible())
  }
  what <- if (post) {
    "post-processing"
  } else {
    paste0("method '", unname(method), "'")
  }
  msg <- paste0(
    "mice() stopped at iteration ",
    iteration,
    ", imputation ",
    imputation,
    ", variable '",
    variable,
    "' (",
    what,
    "):\n  ",
    conditionMessage(e)
  )
  cond <- structure(
    class = c("mice_sampler_error", "error", "condition"),
    list(
      message = msg,
      call = NULL,
      parent = e,
      iteration = iteration,
      imputation = imputation,
      variable = variable,
      method = unname(method),
      post = post
    )
  )
  stop(cond)
}
