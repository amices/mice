#' Creates a \code{method} argument
#'
#' This helper function creates a valid \code{method} vector. The
#' \code{method} vector is an argument to the \code{mice} function that
#' specifies the method for each block.
#'
#' Every block gets the default method for the type of its variables,
#' also a block without missing data. \code{mice()} does not call the
#' method of a block without cells to impute, so the method has no effect
#' there, except when \code{\link{mice.mids}()} imputes \code{newdata}.
#' \code{Date}, \code{POSIXct} and \code{difftime} variables get the method
#' for numeric data. A block with a variable of a type that \code{mice}
#' cannot impute, such as character, gets the empty method \code{""}.
#' In mice 3.20.1 and earlier, \code{make.method()} gave the empty method
#' to blocks without cells to impute.
#' @inheritParams mice
#' @param where Not used. Kept for compatibility.
#' @return Vector of \code{length(blocks)} element with method names
#' @seealso \code{\link{mice}}
#' @examples
#' make.method(nhanes2)
#' @export
make.method <- function(
  data,
  where = make.where(data),
  blocks = make.blocks(data),
  defaultMethod = c("pmm", "logreg", "polyreg", "polr")
) {
  method <- rep("", length(blocks))
  names(method) <- names(blocks)
  for (j in names(blocks)) {
    yvar <- blocks[[j]]
    y <- data[, yvar, drop = FALSE]
    if (!all(vapply(y, is.imputable.type, logical(1)))) {
      # no method exists for this type, e.g. character
      next
    }
    def <- vapply(y, assign.method, numeric(1))
    k <- if (all(def == def[1L])) def[1L] else 1
    method[j] <- defaultMethod[k]
  }
  method
}

# TRUE for the column types that mice can impute: numeric, factor,
# logical, and the date and time classes, which are imputed as numbers
is.imputable.type <- function(y) {
  is.numeric(y) || is.factor(y) || is.logical(y) || is.time(y)
}

is.time <- function(y) {
  inherits(y, c("Date", "POSIXct", "difftime"))
}

# Gives the numbers v the class and attributes of the time vector
# template, e.g. Date, POSIXct with its time zone, or difftime with its
# units
restore.time <- function(v, template) {
  a <- attributes(template)
  a <- a[intersect(names(a), c("class", "tzone", "units"))]
  v <- as.numeric(v)
  attributes(v) <- a
  v
}


check.method <- function(method, data, where, blocks, defaultMethod) {
  if (is.null(method)) {
    return(make.method(
      data = data,
      where = where,
      blocks = blocks,
      defaultMethod = defaultMethod
    ))
  }
  nimp <- nimp(where, blocks)

  # expand user's imputation method to all visited columns
  # single string supplied by user (implicit assumption of two columns)
  if (length(method) == 1) {
    if (is.passive(method)) {
      stop("Cannot have a passive imputation method for every column.")
    }
    method <- rep(method, length(blocks))
    # no method exists for some types, e.g. character
    imputable <- vapply(
      blocks,
      function(b) {
        all(vapply(data[, b, drop = FALSE], is.imputable.type, logical(1)))
      },
      logical(1)
    )
    method[!imputable] <- ""
  }

  # check the length of the argument
  if (length(method) != length(blocks)) {
    stop("Length of method differs from number of blocks", call. = FALSE)
  }

  # Add names to method if vector is unnamed
  # Careful: Assuming method and blocks are in the same order
  if (is.null(names(method))) {
    names(method) <- names(blocks)
  }

  # Check whether all names(method) are non-empty and match names(blocks)
  if (!all(names(method) %in% names(blocks))) {
    stop(
      "All elements of 'method' must be named and match blocks.",
      call. = FALSE
    )
  }

  # check whether the requested imputation methods are on the search path
  active.check <- !is.passive(method) & nimp > 0 & method != ""
  passive.check <- is.passive(method) & nimp > 0 & method != ""
  check <- all(active.check) & any(passive.check)
  if (check) {
    fullNames <- rep.int("mice.impute.passive", length(method[passive.check]))
  } else {
    fullNames <- paste("mice.impute", method[active.check], sep = ".")
    if (length(method[active.check]) == 0) fullNames <- character(0)
  }

  # stop early if an active imputation method does not exist
  active <- unique(method[which(active.check & !is.na(method))])
  found <- vapply(
    active,
    function(a) exists(paste0("mice.impute.", a), mode = "function"),
    logical(1)
  )
  if (!all(found)) {
    stop(
      "Imputation method(s) not found: ",
      paste0("'", active[!found], "'", collapse = ", "),
      ". There is no function ",
      paste0("mice.impute.", active[!found], "()", collapse = ", "),
      ". Check the spelling, or load the package that provides it.",
      call. = FALSE
    )
  }

  # type checks on built-in imputation methods, for the blocks with cells
  # to impute (the method of other blocks is not called)
  for (j in names(blocks)) {
    if (nimp[[j]] == 0L) {
      next
    }
    vname <- blocks[[j]]
    y <- data[, vname, drop = FALSE]
    mj <- method[j]
    mlist <- list(
      m1 = c("logreg", "logreg.boot", "polyreg", "lda", "polr", "lasso.logreg"),
      m2 = c(
        "norm",
        "norm.nob",
        "norm.predict",
        "norm.boot",
        "mean",
        "2l.norm",
        "2l.pan",
        "2lonly.norm",
        "2lonly.pan",
        "quadratic",
        "ri",
        "lasso.norm"
      ),
      m3 = c(
        "norm",
        "norm.nob",
        "norm.predict",
        "norm.boot",
        "mean",
        "2l.norm",
        "2l.pan",
        "2lonly.norm",
        "2lonly.pan",
        "quadratic",
        "logreg",
        "logreg.boot",
        "lasso.logreg",
        "ri",
        "lasso.norm"
      )
    )
    cond1 <- sapply(y, is.numeric)
    cond2 <- sapply(y, is.factor) & sapply(y, nlevels) == 2
    cond3 <- sapply(y, is.factor) & sapply(y, nlevels) > 2
    if (any(cond1) && mj %in% mlist$m1) {
      warning(
        "Type mismatch for variable(s): ",
        paste(vname[cond1], collapse = ", "),
        "\nImputation method ",
        mj,
        " is for categorical data.",
        call. = FALSE
      )
    }
    if (any(cond2) && mj %in% mlist$m2) {
      warning(
        "Type mismatch for variable(s): ",
        paste(vname[cond2], collapse = ", "),
        "\nImputation method ",
        mj,
        " is not for factors.",
        call. = FALSE
      )
    }
    if (any(cond3) && mj %in% mlist$m3) {
      warning(
        "Type mismatch for variable(s): ",
        paste(vname[cond3], collapse = ", "),
        "\nImputation method ",
        mj,
        " is not for factors with >2 levels.",
        call. = FALSE
      )
    }
  }
  unlist(method)
}


# assign methods based on type,
# use method 1 if there is no single method within the block
assign.method <- function(y) {
  if (is.numeric(y)) {
    return(1)
  }
  if (nlevels(y) == 2) {
    return(2)
  }
  if (is.ordered(y) && nlevels(y) > 2) {
    return(4)
  }
  if (nlevels(y) > 2) {
    return(3)
  }
  if (is.logical(y)) {
    return(2)
  }
  1
}
