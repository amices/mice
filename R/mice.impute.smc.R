#' Substantive-model-compatible imputation of a block by SMC-FCS
#'
#' Imputes a block of variables by substantive model compatible fully
#' conditional specification (SMC-FCS, Bartlett et al. 2015) inside the
#' Gibbs sampler of \code{mice()}. Each iteration runs one SMC-FCS cycle
#' by \code{smcfcs::smcfcs.cycle()}, so that the imputations of the block
#' are compatible with the substantive (analysis) model. Variables outside
#' the block are imputed by ordinary \code{mice} methods.
#'
#' @aliases mice.impute.smc smc
#' @param data A data frame with the current completed data, as passed by
#' the sampler.
#' @param formula The substantive model, given as the block's formula in
#' the \code{formulas} argument of \code{mice()}, e.g.
#' \code{y ~ x1 + I(x1^2) + x2}, or \code{Surv(t, d) ~ x1 + x2} for
#' \code{"coxph"} and \code{"compet"}.
#' @param r,where,ignore The response indicator, the \code{where} matrix
#' and the \code{ignore} vector, as passed by the sampler.
#' @param block The names of the variables in the block, as passed by the
#' sampler.
#' @param cycleState The state of the chain, as passed by the sampler.
#' @param smtype The type of substantive model: one of \code{"lm"},
#' \code{"logistic"}, \code{"brlogistic"}, \code{"poisson"},
#' \code{"coxph"} or \code{"compet"}.
#' @param smmethod A named character vector with the \pkg{smcfcs}
#' imputation method for incomplete covariates in the block, e.g.
#' \code{c(x1 = "norm", x2 = "logreg")}. The methods are those of the
#' \code{method} argument of \code{smcfcs::smcfcs()}: \code{"norm"},
#' \code{"logreg"}, \code{"brlogreg"}, \code{"poisson"}, \code{"podds"}
#' and \code{"mlogit"}. Methods of \code{mice} such as \code{"pmm"} cannot
#' be used, because SMC-FCS draws a covariate by rejection sampling from a
#' parametric model for it. \pkg{smcfcs} has no defaults, so
#' \code{mice.impute.smc()} sets one for each covariate that is not named,
#' from its type: \code{"norm"} for numeric, \code{"logreg"} for binary (a
#' factor with two levels, or numeric 0/1), \code{"podds"} for an ordered
#' factor and \code{"mlogit"} for other factors. An entry may also be an
#' \pkg{smcfcs} passive expression without \code{~}, e.g.
#' \code{c(x1sq = "x1^2")}.
#' @param auxiliary A character vector with the names of auxiliary
#' variables: variables outside the substantive model that are used as
#' predictors of the incomplete covariates in the block. Adding them to
#' the substantive model instead is usually advisable (see Details). They
#' must not be in the block. If incomplete, they are imputed by \code{mice}
#' in blocks of their own, with any method that \code{mice} supports, e.g.
#' \code{"pmm"}, unlike the covariates in the block, which take an
#' \pkg{smcfcs} method (see \code{smmethod}).
#' @param predictorMatrix An optional square matrix with row and column
#' names, in the format of \pkg{smcfcs}: a 1 in row \code{i} and column
#' \code{j} uses variable \code{j} as a predictor of incomplete covariate
#' \code{i}. Rows and columns that are absent count as 0. Give either
#' \code{auxiliary} or \code{predictorMatrix}, not both:
#' \code{auxiliary} adds variables to the default predictors of
#' \pkg{smcfcs} (see Details), while \code{predictorMatrix} replaces them.
#' Giving both is an error.
#' @param rjlimit The number of candidates in the second stage of
#' rejection sampling. For a covariate with method \code{"norm"} or
#' \code{"poisson"}, \pkg{smcfcs} first tries a small number of single
#' candidates per case. For each case without an accepted candidate, it
#' then draws \code{rjlimit} candidates at once. If none of these is
#' accepted, the case counts as a failure and keeps a rejected draw. The
#' default is 1000. See also \code{smcfcs::smcfcs()}.
#' @param noisy Logical. If \code{TRUE}, \pkg{smcfcs} prints the fitted
#' models.
#' @param format Only \code{"imputes"} is supported.
#' @param \dots Other arguments, not used.
#' @return A list with the imputations for the missing cells of each
#' variable in the block, with the state of the chain as attribute
#' \code{"cycleState"}.
#'
#' @details
#' \emph{Setting up the block.} The method is a block method, so the block
#' has to be given explicitly through the \code{blocks} argument of
#' \code{mice()}. It must hold exactly the incomplete variables of the
#' substantive model: the outcome, if it is incomplete, and the incomplete
#' covariates. The method checks this and stops with an error that names
#' the variables to add or remove. The substantive model is the block's
#' formula in \code{formulas}. The other arguments are given through
#' \code{blots}, e.g.
#' \code{blots = list(smc = list(smtype = "lm", auxiliary = "aux1"))}.
#'
#' Squares and interactions are written in the formula, e.g.
#' \code{I(x1^2)} or \code{x1:x2}, as in the later analysis. A passive
#' method of \code{mice} (\code{"~I(x1^2)"}) is not suitable inside the
#' block, because \pkg{smcfcs} does not update it within a cycle.
#'
#' \emph{Covariate models.} Each incomplete covariate in the block has its
#' own imputation model. The predictors of that model are columns of the
#' data, not terms of the formula, and they enter linearly. By default, as
#' in \pkg{smcfcs}, they are the other incomplete covariates and the fully
#' observed variables whose name is a term of the formula on its own. For
#' example, with formula \code{y ~ x + I(z^2)}, incomplete \code{x} and
#' fully observed \code{z}, the model for \code{x} has no predictors:
#' \code{z} is not a term on its own, and \code{z^2} is not a column. Both
#' still enter the substantive model, which is used to impute the outcome
#' (if it is incomplete) and to draw the missing values of \code{x}. The
#' default thus assumes
#' that \code{x} does not depend on \code{z} given the other predictors.
#' Likewise, an incomplete covariate \code{x1} in \code{x1 + I(x1^2)}
#' predicts the other covariates as \code{x1}, never as \code{x1^2}.
#'
#' \emph{Auxiliary variables.} The argument \code{auxiliary} adds columns
#' to the default predictors, e.g. \code{auxiliary = "z"} adds \code{z} as
#' a linear predictor. To add \code{z^2}, first create a column that holds
#' it. The argument \code{predictorMatrix} replaces the default predictors
#' instead. The \code{predictorMatrix} argument of
#' \code{mice()} is not used for the block. An incomplete auxiliary
#' variable is imputed in its own block by any method of \code{mice}, such
#' as \code{"pmm"} or \code{"cart"}, and enters the block with its current
#' imputations; only the covariates in the block are restricted to the
#' methods of \pkg{smcfcs}. Note that an auxiliary variable
#' that is not in the substantive model is assumed to be conditionally
#' independent of the outcome, given the covariates. This assumption can
#' be avoided, and that is usually advisable: add the variable to the
#' formula of the block, and leave it out of the model that is fitted to
#' the imputed data, e.g. \code{formulas = list(smc = y ~ z + x + I(x^2) + v)}
#' and \code{with(imp, lm(y ~ z + x + I(x^2)))}. An incomplete variable
#' added in this way must be in the block, with an \pkg{smcfcs} method.
#'
#' \emph{Outcome.} For \code{"lm"}, \code{"logistic"}, \code{"brlogistic"}
#' and \code{"poisson"}, a missing outcome is imputed from the substantive
#' model. The outcome update then refits the substantive model on the rows
#' with an observed outcome only, while the covariate updates use all rows.
#' For \code{"coxph"} and \code{"compet"}, the time and event indicator
#' must not have missing values; censored times are allowed. For
#' \code{"compet"}, the formula \code{Surv(t, d) ~ x1 + x2} defines a Cox
#' model with the same covariates for each cause,
#' \code{Surv(t, d == k) ~ x1 + x2} for every value \code{k} of \code{d}
#' other than 0 (censored).
#'
#' \emph{Differences from \code{smcfcs::smcfcs()}.} \code{mice()} starts
#' from its own initial imputations (random draws from the observed
#' values), so the results differ from those of \code{smcfcs()} under the
#' same seed. Convergence is checked with the chain means and variances of
#' \code{mice} (e.g. \code{plot(imp)}). The number of rejection sampling
#' failures is written to the \code{loggedEvents}, one row per chain, e.g.
#' \code{"3 rejection sampling failures (0.063\%)"}. The count covers all
#' variables of the block and all iterations of the call to \code{mice()}
#' or \code{mice.mids()}. The percentage is relative to the number of
#' cases imputed by rejection sampling: each missing value of a
#' \code{"norm"} or \code{"poisson"} covariate, once per iteration (see
#' \code{rjlimit}). If it is more than 1\%, the
#' message adds \code{"; increase rjlimit"}.
#'
#' \emph{Limitations.} The method does not support \code{where} differing
#' from \code{is.na(data)} within the block, nor \code{ignore}. The
#' substantive model types \code{"weibull"}, \code{"dtsam"},
#' \code{"flexsurv"}, case-cohort and nested case-control designs,
#' measurement error (\code{"latnorm"}, \code{errorProneMatrix}) and
#' coarsened factor covariates (\code{restrictions}) are available through
#' \code{smcfcs::smcfcs()}. Passing \code{errorProneMatrix} or
#' \code{restrictions} through \code{blots} is an error. For
#' \code{"compet"}, \pkg{smcfcs} allows different covariates for each
#' cause, while \code{mice.impute.smc()} uses the same covariates for all
#' causes; use \code{smcfcs::smcfcs()} for different models per cause.
#'
#' The method needs a version of \pkg{smcfcs} that has
#' \code{smcfcs.cycle()}. The method is called \code{smc} rather than
#' \code{smcfcs}, because \pkg{miceadds} has its own method
#' \code{mice.impute.smcfcs()}.
#'
#' @references
#' Bartlett, J.W., Seaman, S.R., White, I.R., Carpenter, J.R. (2015).
#' Multiple imputation of covariates by fully conditional specification:
#' accommodating the substantive model. \emph{Statistical Methods in
#' Medical Research}, \bold{24}(4), 462-487.
#' \doi{10.1177/0962280214521348}
#' @keywords datagen
#' @examples
#' if (requireNamespace("smcfcs", quietly = TRUE) &&
#'   exists("smcfcs.cycle", asNamespace("smcfcs"))) {
#'   # quadratic effect of the incomplete x on y
#'   dat <- smcfcs::ex_linquad[, c("y", "z", "x", "v")]
#'   blocks <- make.blocks(list(smc = "x", "y", "z", "v"))
#'   meth <- make.method(dat, blocks = blocks)
#'   meth["smc"] <- "smc"
#'   # v in the substantive model of the imputations, but not in the
#'   # analysis model
#'   imp <- mice(dat,
#'     blocks = blocks, method = meth,
#'     formulas = list(smc = y ~ z + x + I(x^2) + v),
#'     blots = list(smc = list(smtype = "lm")),
#'     m = 5, maxit = 5, seed = 1, print = FALSE
#'   )
#'   fit <- with(imp, lm(y ~ z + x + I(x^2)))
#'   print(summary(pool(fit)))
#'
#'   # or, under the stronger assumption that v is unrelated to y given
#'   # the covariates of the substantive model, omit v from the formula
#'   # and use it as an auxiliary variable for imputing x
#'   imp2 <- mice(dat,
#'     blocks = blocks, method = meth,
#'     formulas = list(smc = y ~ z + x + I(x^2)),
#'     blots = list(smc = list(smtype = "lm", auxiliary = "v")),
#'     m = 5, maxit = 5, seed = 1, print = FALSE
#'   )
#'   fit2 <- with(imp2, lm(y ~ z + x + I(x^2)))
#'   summary(pool(fit2))
#' }
#' @export
mice.impute.smc <- function(
  data,
  formula,
  r,
  where,
  ignore,
  block,
  cycleState = NULL,
  smtype,
  smmethod = NULL,
  auxiliary = NULL,
  predictorMatrix = NULL,
  rjlimit = 1000,
  noisy = FALSE,
  format = "imputes",
  ...
) {
  check.smcfcs()
  if (missing(formula) || is.null(formula)) {
    stop(
      "mice.impute.smc() needs the substantive model as the formula of ",
      "the block, e.g. formulas = list(smc = y ~ x1 + x2)",
      call. = FALSE
    )
  }
  if (missing(smtype)) {
    stop(
      "mice.impute.smc() needs smtype in blots, ",
      "e.g. blots = list(smc = list(smtype = \"lm\"))",
      call. = FALSE
    )
  }
  if (format != "imputes") {
    stop("mice.impute.smc() supports only format = \"imputes\"", call. = FALSE)
  }
  unsupported <- intersect(
    names(list(...)),
    c("restrictions", "errorProneMatrix")
  )
  if (length(unsupported) > 0L) {
    stop(
      "mice.impute.smc() does not support ",
      paste(unsupported, collapse = ", "),
      "; use smcfcs::smcfcs() instead",
      call. = FALSE
    )
  }

  inputs <- smc.inputs(
    data = data,
    formula = formula,
    r = r,
    where = where,
    ignore = ignore,
    block = block,
    smtype = smtype,
    smmethod = smmethod,
    auxiliary = auxiliary,
    predictorMatrix = predictorMatrix
  )

  res <- smcfcs::smcfcs.cycle(
    data = data[, inputs$cols, drop = FALSE],
    r = inputs$r,
    smtype = smtype,
    smformula = inputs$smformula,
    method = inputs$method,
    predictorMatrix = inputs$predictorMatrix,
    rjlimit = rjlimit,
    noisy = noisy,
    verbose = FALSE,
    cycleState = cycleState
  )

  out <- list()
  for (j in block) {
    out[[j]] <- res$data[!r[, j], j]
  }
  # count the draws by rejection sampling, for the percentage of failures
  state <- res$cycleState
  rj <- inputs$method %in% c("norm", "poisson")
  state$rjDrawCount <- (if (is.null(state$rjDrawCount)) {
    0
  } else {
    state$rjDrawCount
  }) +
    sum(!inputs$r[, rj, drop = FALSE])
  attr(out, "cycleState") <- state
  out
}


# Substantive model types supported by mice.impute.smc()
smc.smtypes <- c("lm", "logistic", "brlogistic", "poisson", "coxph", "compet")


# Stops if smcfcs or its function smcfcs.cycle() is not available
check.smcfcs <- function() {
  install.on.demand("smcfcs")
  if (
    !requireNamespace("smcfcs", quietly = TRUE) ||
      !exists("smcfcs.cycle", envir = asNamespace("smcfcs"), inherits = FALSE)
  ) {
    stop(
      "mice.impute.smc() needs smcfcs 2.1.0 or later",
      call. = FALSE
    )
  }
  invisible(NULL)
}


# Builds the inputs of smcfcs::smcfcs.cycle() for mice.impute.smc():
# the columns of data to pass (cols), and for these columns r, method and
# predictorMatrix, together with smformula as a string (a vector of
# strings for compet). The result is the same in every iteration, so that
# smcfcs.cycle() reuses its setup.
smc.inputs <- function(
  data,
  formula,
  r,
  where,
  ignore,
  block,
  smtype,
  smmethod = NULL,
  auxiliary = NULL,
  predictorMatrix = NULL
) {
  if (!is.character(smtype) || length(smtype) != 1L) {
    stop("smtype must be a single string", call. = FALSE)
  }
  if (!smtype %in% smc.smtypes) {
    stop(
      "smtype \"",
      smtype,
      "\" is not supported by mice.impute.smc(); use one of ",
      paste0("\"", smc.smtypes, "\"", collapse = ", "),
      ", or smcfcs::smcfcs()",
      call. = FALSE
    )
  }
  formula <- as.formula(formula)
  if (length(formula) != 3L) {
    stop("the formula of the block needs an outcome", call. = FALSE)
  }
  vnames <- colnames(data)
  survival <- smtype %in% c("coxph", "compet")

  # outcome and covariates of the substantive model
  lhs <- formula[[2L]]
  if (survival) {
    if (
      !is.call(lhs) ||
        length(lhs) != 3L ||
        !is.name(lhs[[2L]]) ||
        !is.name(lhs[[3L]])
    ) {
      stop(
        "for smtype \"",
        smtype,
        "\", the outcome must be of the form Surv(t, d)",
        call. = FALSE
      )
    }
  } else if (!is.name(lhs)) {
    stop("the outcome must be a single variable", call. = FALSE)
  }
  yvars <- all.vars(lhs)
  xvars <- all.vars(formula[[3L]])
  unknown <- setdiff(c(yvars, xvars), vnames)
  if (length(unknown) > 0L) {
    stop(
      "variable(s) in the formula not in the data: ",
      paste(unknown, collapse = ", "),
      call. = FALSE
    )
  }

  # smmethod: given entries and defaults
  if (!is.null(smmethod)) {
    if (
      !is.character(smmethod) ||
        is.null(names(smmethod)) ||
        any(names(smmethod) == "")
    ) {
      stop("smmethod must be a named character vector", call. = FALSE)
    }
    bad <- setdiff(names(smmethod), setdiff(block, yvars))
    if (length(bad) > 0L) {
      stop(
        "smmethod names variable(s) that are not incomplete covariates in ",
        "the block: ",
        paste(bad, collapse = ", "),
        call. = FALSE
      )
    }
  }
  known <- smc.methods
  for (j in names(smmethod)) {
    check.smmethod(smmethod[[j]], j, vnames)
  }
  passive <- names(smmethod)[!smmethod %in% known]
  pvars <- intersect(
    unlist(lapply(smmethod[passive], function(e) {
      all.vars(str2lang(e))
    })),
    vnames
  )

  # the block: exactly the incomplete variables of the model
  incomplete <- vnames[colSums(!r) > 0L]
  if (survival) {
    ymis <- intersect(yvars, incomplete)
    if (length(ymis) > 0L) {
      stop(
        "for smtype \"",
        smtype,
        "\", the outcome must be complete; incomplete: ",
        paste(ymis, collapse = ", "),
        call. = FALSE
      )
    }
  }
  expected <- intersect(vnames, c(yvars, xvars, pvars, passive))
  expected <- intersect(expected, incomplete)
  add <- setdiff(expected, block)
  remove <- setdiff(block, expected)
  if (length(add) > 0L || length(remove) > 0L) {
    stop(
      "the block must hold exactly the incomplete variables of the ",
      "substantive model",
      if (length(add) > 0L) {
        paste0("; add: ", paste(add, collapse = ", "))
      },
      if (length(remove) > 0L) {
        paste0("; remove: ", paste(remove, collapse = ", "))
      },
      call. = FALSE
    )
  }
  if (
    !identical(
      unname(where[, block, drop = FALSE]),
      unname(!r[, block, drop = FALSE])
    )
  ) {
    stop(
      "mice.impute.smc() needs where equal to is.na(data) for the block",
      call. = FALSE
    )
  }
  if (any(ignore)) {
    stop("mice.impute.smc() does not support ignore", call. = FALSE)
  }

  # predictors
  if (!is.null(auxiliary) && !is.null(predictorMatrix)) {
    stop("give either auxiliary or predictorMatrix, not both", call. = FALSE)
  }
  if (!is.null(auxiliary)) {
    auxiliary <- as.character(auxiliary)
    unknown <- setdiff(auxiliary, vnames)
    if (length(unknown) > 0L) {
      stop(
        "auxiliary variable(s) not in the data: ",
        paste(unknown, collapse = ", "),
        call. = FALSE
      )
    }
    inblock <- intersect(auxiliary, block)
    if (length(inblock) > 0L) {
      stop(
        "auxiliary variable(s) must not be in the block: ",
        paste(inblock, collapse = ", "),
        call. = FALSE
      )
    }
  }
  pmvars <- character(0)
  if (!is.null(predictorMatrix)) {
    predictorMatrix <- as.matrix(predictorMatrix)
    rn <- rownames(predictorMatrix)
    cn <- colnames(predictorMatrix)
    if (is.null(rn) || is.null(cn)) {
      stop("predictorMatrix needs row and column names", call. = FALSE)
    }
    unknown <- setdiff(c(rn, cn), vnames)
    if (length(unknown) > 0L) {
      stop(
        "predictorMatrix names variable(s) not in the data: ",
        paste(unknown, collapse = ", "),
        call. = FALSE
      )
    }
    pmvars <- cn[colSums(predictorMatrix != 0) > 0L]
  }

  # columns passed to smcfcs, in the order of data
  cols <- vnames[vnames %in% c(yvars, xvars, pvars, block, auxiliary, pmvars)]
  outside <- setdiff(cols, block)
  na <- outside[vapply(data[outside], anyNA, logical(1))]
  if (length(na) > 0L) {
    stop(
      "variable(s) used by the block have missing values; impute them in ",
      "their own block: ",
      paste(na, collapse = ", "),
      call. = FALSE
    )
  }

  rs <- r[, cols, drop = FALSE]
  rs[, !cols %in% block] <- TRUE
  dimnames(rs) <- NULL

  method <- stats::setNames(rep("", length(cols)), cols)
  for (j in setdiff(intersect(block, cols), yvars)) {
    method[j] <- if (j %in% names(smmethod)) {
      smmethod[[j]]
    } else {
      smc.default.method(data[[j]], j)
    }
  }

  smformula <- smc.smformula(formula, smtype, data)

  pm <- NULL
  if (!is.null(predictorMatrix)) {
    pm <- matrix(0, length(cols), length(cols), dimnames = list(cols, cols))
    rr <- intersect(rownames(predictorMatrix), cols)
    cc <- intersect(colnames(predictorMatrix), cols)
    pm[rr, cc] <- predictorMatrix[rr, cc] != 0
  } else if (!is.null(auxiliary)) {
    # the default of smcfcs, plus the auxiliary variables
    labels <- attr(terms(formula), "term.labels")
    fullobs <- cols[colSums(!rs) == 0L & cols %in% labels]
    partial <- names(method)[method %in% known]
    pm <- matrix(0, length(cols), length(cols), dimnames = list(cols, cols))
    for (j in partial) {
      pm[j, c(setdiff(partial, j), fullobs, auxiliary)] <- 1
    }
  }

  list(
    cols = cols,
    r = rs,
    method = unname(method),
    smformula = smformula,
    predictorMatrix = if (!is.null(pm)) unname(pm)
  )
}


# Covariate methods of smcfcs supported by mice.impute.smc()
smc.methods <- c("norm", "logreg", "brlogreg", "poisson", "podds", "mlogit")


# Stops unless method e for variable j is one of smc.methods or an smcfcs
# passive expression. A single name that is not a column of the data, such
# as "pmm", is taken as a mistaken method name, not as an expression.
check.smmethod <- function(e, j, vnames) {
  if (e %in% smc.methods) {
    return(invisible(NULL))
  }
  hint <- paste0(
    "; use one of ",
    paste(smc.methods, collapse = ", "),
    ", or an smcfcs passive expression such as \"x^2\""
  )
  if (grepl("^\\s*~", e)) {
    stop(
      "smmethod \"",
      e,
      "\" for ",
      j,
      " is a mice passive method, which is not suitable inside the block; ",
      "write the term in the formula, e.g. I(x^2), or use an smcfcs ",
      "passive expression without ~",
      call. = FALSE
    )
  }
  ex <- tryCatch(str2lang(e), error = function(err) NULL)
  if (is.null(ex) || (is.name(ex) && !as.character(ex) %in% vnames)) {
    stop(
      "smmethod \"",
      e,
      "\" for ",
      j,
      " is not an smcfcs method",
      if (identical(e, "latnorm")) " supported by mice.impute.smc()",
      hint,
      call. = FALSE
    )
  }
  invisible(NULL)
}


# Default smcfcs method for an incomplete covariate x named j
smc.default.method <- function(x, j) {
  if (is.factor(x)) {
    if (is.ordered(x)) {
      return("podds")
    }
    return(if (nlevels(x) == 2L) "logreg" else "mlogit")
  }
  if (is.logical(x)) {
    return("logreg")
  }
  if (is.numeric(x)) {
    return(if (all(x %in% c(0, 1))) "logreg" else "norm")
  }
  stop(
    "no default smmethod for variable ",
    j,
    " of class ",
    class(x)[1L],
    "; set it in smmethod",
    call. = FALSE
  )
}


# The substantive model as smcfcs wants it: a string, or for compet a
# vector of strings, one per cause d == k for the values k != 0 of d
smc.smformula <- function(formula, smtype, data) {
  rhs <- paste(deparse(formula[[3L]], width.cutoff = 500L), collapse = " ")
  if (smtype != "compet") {
    lhs <- paste(deparse(formula[[2L]], width.cutoff = 500L), collapse = " ")
    return(paste(lhs, "~", rhs))
  }
  lhs <- formula[[2L]]
  d <- as.character(lhs[[3L]])
  causes <- sort(unique(data[[d]]))
  causes <- causes[causes != 0]
  if (length(causes) < 2L) {
    stop(
      "for smtype \"compet\", the event indicator ",
      d,
      " needs at least two causes besides 0 (censored)",
      call. = FALSE
    )
  }
  surv <- paste(deparse(lhs[[1L]]), collapse = "")
  time <- paste(deparse(lhs[[2L]]), collapse = "")
  paste0(surv, "(", time, ", ", d, " == ", causes, ") ~ ", rhs)
}
