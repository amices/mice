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
  post.globals = NULL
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
          empt <- theMethod == "" || nimp[[h]] == 0L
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
                      ...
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
                mis <- !r
                mis[, setdiff(colnames(data), b)] <- FALSE
                data[mis] <- NA

                fm <- impute.fun(paste("mice.impute", theMethod, sep = "."))
                if (ct == "formula") {
                  imputes <- do.call(
                    fm,
                    args = list(
                      data = data,
                      formula = ff,
                      ...
                    )
                  )
                } else if (ct == "pred") {
                  # the variables in the block are targets, also when
                  # make.predictorMatrix() set a single-variable block
                  # named after its variable to 0 (#379)
                  type <- pred
                  type[b][type[b] == 0] <- 1
                  imputes <- do.call(
                    fm,
                    args = list(
                      data = data,
                      type = type,
                      ...
                    )
                  )
                } else {
                  stop("Cannot call function of type ", ct, call. = FALSE)
                }
                if (is.null(imputes)) {
                  stop("No imputations from ", theMethod, h, call. = FALSE)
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
  list(iteration = maxit, imp = imp, chainMean = chainMean, chainVar = chainVar)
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
  ...
) {
  j <- yname[1L]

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

  if (ct == "formula") {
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
  if (all(!wy)) {
    return(numeric(0))
  }

  cc <- wy[where[, j]]
  if (k == 1L) {
    check.df(x, y, ry)
  }

  # remove linear dependencies
  keep <- remove.lindep(x, y, ry, ...)
  x <- x[, keep, drop = FALSE]
  type <- type[keep]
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
