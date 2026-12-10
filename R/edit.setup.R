mice.edit.setup <- function(
  data,
  setup,
  user.visitSequence,
  allow.na = FALSE,
  remove.constant = TRUE,
  remove.collinear = TRUE,
  remove_collinear = TRUE,
  ...,
  filled = character(0)
) {
  # legacy handling
  if (!remove_collinear) {
    remove.collinear <- FALSE
  }

  # edits the imputation model setup
  # When it detec constant or collinear variables, write in loggedEvents
  # and continues imputation with reduced model

  pred <- setup$predictorMatrix
  meth <- setup$method
  vis <- setup$visitSequence
  post <- setup$post

  # FIXME: this function is not yet adapted to blocks
  if (
    ncol(pred) != nrow(pred) ||
      length(meth) != nrow(pred) ||
      ncol(data) != nrow(pred)
  ) {
    return(setup)
  }

  varnames <- colnames(data)
  didlog <- FALSE

  # remove constant variables but leave passive variables untouched
  for (j in seq_len(ncol(data))) {
    # keep variables that are filled by a stored model
    if (!is.passive(meth[j]) && !varnames[j] %in% filled) {
      d.j <- data[, j]
      v <- if (is.character(d.j)) NA else var(as.numeric(d.j), na.rm = TRUE)
      constant <- if (allow.na) {
        if (is.na(v)) FALSE else v < 1000 * .Machine$double.eps
      } else {
        is.na(v) || v < 1000 * .Machine$double.eps
      }
      didlog <- FALSE
      if (constant && any(pred[, j] != 0) && remove.constant) {
        out <- varnames[j]
        pred[, j] <- 0
        updateLog(
          out = out,
          meth = if (is.character(d.j)) "character" else "constant"
        )
        didlog <- TRUE
      }
      if (constant && meth[j] != "" && remove.constant) {
        out <- varnames[j]
        pred[j, ] <- 0
        if (!didlog) {
          updateLog(out = out, meth = "constant")
        }
        meth[j] <- ""
        vis <- vis[vis != j]
        post[j] <- ""
      }
    }
  }

  ## remove collinear variables
  ispredictor <- apply(pred != 0, 2, any)
  if (any(ispredictor)) {
    droplist <- find.collinear(data[, ispredictor, drop = FALSE], ...)
  } else {
    droplist <- NULL
  }
  droplist <- setdiff(droplist, filled)
  if (length(droplist) > 0) {
    for (k in seq_along(droplist)) {
      j <- which(varnames %in% droplist[k])
      didlog <- FALSE
      if (any(pred[, j] != 0) && remove.collinear) {
        # remove as predictor
        out <- varnames[j]
        pred[, j] <- 0
        updateLog(out = out, meth = "collinear")
        didlog <- TRUE
      }
      if (meth[j] != "" && remove.collinear) {
        out <- varnames[j]
        pred[j, ] <- 0
        if (!didlog) {
          updateLog(out = out, meth = "collinear")
        }
        meth[j] <- ""
        vis <- vis[vis != j]
        post[j] <- ""
      }
    }
  }

  if (all(pred == 0L) && didlog) {
    stop(
      "`mice` detected constant and/or collinear variables. No predictors were left after their removal."
    )
  }

  # Detect passive methods
  is_passive <- grepl("^~", meth)

  # By default, place passive at the end of the visitSequence
  if (is.null(user.visitSequence)) {
    active_vars <- vis[!is_passive]
    passive_vars <- vis[is_passive]
    vis <- c(active_vars, passive_vars)
  }

  setup$predictorMatrix <- pred
  setup$visitSequence <- vis
  setup$post <- post
  setup$method <- meth
  setup
}

# Returns the columns with cells to impute, an empty method and a type
# that mice cannot impute, e.g. character
no.imputable.type <- function(data, method, where, blocks) {
  out <- character(0)
  for (h in names(blocks)) {
    if (!identical(unname(method[h]), "")) {
      next
    }
    for (j in blocks[[h]]) {
      if (any(where[, j]) && !is.imputable.type(data[[j]])) {
        out <- c(out, j)
      }
    }
  }
  out
}

# Returns the names of the blocks that are imputed from a predictor row
# without any predictor, e.g. a complete variable with a zero row in
# predictorMatrix that is imputed because `where` asks for it. Such blocks
# are imputed by an intercept-only model, which may be intended (#602).
no.predictors <- function(method, predictorMatrix, where, blocks, calltype) {
  nimp <- nimp(where, blocks)
  out <- character(0)
  for (h in names(blocks)) {
    if (
      !isTRUE(nimp[h] > 0) ||
        is.na(method[h]) ||
        method[h] == "" ||
        is.passive(method[h]) ||
        !identical(unname(calltype[h]), "pred") ||
        !h %in% rownames(predictorMatrix)
    ) {
      next
    }
    if (all(predictorMatrix[h, ] == 0)) {
      out <- c(out, h)
    }
  }
  out
}
