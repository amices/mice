# Functions to store and reuse imputation models, for tasks "train" and
# "fill" of mice().
#
# Inside mice(), `models` is an environment with one environment per
# variable, which holds one environment per imputation ("1", "2", ...).
# The elementary imputation methods write their model into the latter. In
# the mids object, `models` is a list per variable of m lists.

# Methods that support tasks "train" and "fill"
train.methods <- function() {
  c("pmm", "norm", "logreg", "polyreg", "polr")
}

# Returns the models environment with an empty environment for each
# variable to train and each imputation
initialize.models.env <- function(models = NULL, tasks, m) {
  models <- import.models.env(models)
  for (j in names(tasks)[tasks == "train"]) {
    models[[j]] <- new.env(parent = emptyenv())
    for (i in seq_len(m)) {
      models[[j]][[as.character(i)]] <- new.env(parent = emptyenv())
    }
  }
  models
}

# Converts the list of models in a mids object into nested environments
import.models.env <- function(models = NULL) {
  env <- new.env(parent = emptyenv())
  for (j in names(models)) {
    env[[j]] <- new.env(parent = emptyenv())
    for (i in seq_along(models[[j]])) {
      env[[j]][[as.character(i)]] <- list2env(
        models[[j]][[i]],
        parent = emptyenv()
      )
    }
  }
  env
}

# Converts the nested environments into a list of models, with variables
# in the order of vars. Variables without a stored model are left out.
# Returns NULL if there are no models.
export.models.env <- function(env, vars = sort(names(env))) {
  out <- list()
  for (j in intersect(vars, names(env))) {
    ids <- sort(as.integer(names(env[[j]])))
    lst <- lapply(as.character(ids), function(i) model.as.list(env[[j]][[i]]))
    if (all(lengths(lst) > 0L)) {
      out[[j]] <- lst
    }
  }
  if (length(out) > 0L) out
}

# As as.list.environment(), but with the elements in alphabetical order
model.as.list <- function(env) {
  mget(sort(names(env)), envir = env)
}

# Returns the environment with the model of variable j for imputation i.
# If there are fewer models than imputations, the models are recycled.
get.model <- function(models, j, i) {
  env <- models[[j]]
  if (is.null(env)) {
    return(NULL)
  }
  env[[as.character((i - 1L) %% length(env) + 1L)]]
}

# Checks that model is an environment if the task needs it
check.model.exists <- function(model, task) {
  if (task != "impute" && !is.environment(model)) {
    stop("`model` must be an environment for task '", task, "'.", call. = FALSE)
  }
  invisible(NULL)
}

# The class of variable y as stored in the model
model.class <- function(y) {
  if (is.ordered(y)) "ordered" else class(y)[1L]
}

# Stores the description of the data in the model, before training
store.model.data <- function(model, y, x, formula) {
  # remove what a previous iteration stored
  rm(list = names(model), envir = model)
  model$formula <- paste(deparse(formula), collapse = "")
  model$xnames <- colnames(x)
  model$class <- model.class(y)
  model$levels <- levels(y)
  invisible(model)
}

# Selects the predictors of the model from the model matrix x
select.model.x <- function(model, x, yname) {
  notfound <- setdiff(model$xnames, colnames(x))
  if (length(notfound) > 0L) {
    stop(
      "The model for '",
      yname,
      "' uses predictors not found in the data: ",
      paste(notfound, collapse = ", "),
      call. = FALSE
    )
  }
  x[, model$xnames, drop = FALSE]
}

# Replaces the methods of the variables to fill by those of their models
overwrite.method <- function(method, blocks, tasks, models) {
  for (h in names(blocks)) {
    for (j in blocks[[h]]) {
      if (identical(unname(tasks[j]), "fill")) {
        stored <- models[[j]][[1L]]$setup$method
        if (!is.null(stored)) {
          method[h] <- stored
        }
      }
    }
  }
  method
}

# The type of the mids object, for the given tasks
store.type <- function(tasks, compact = FALSE) {
  u <- unique(unname(tasks))
  store <- if (length(u) == 0L) {
    "impute"
  } else if (length(u) == 1L) {
    u
  } else {
    "train"
  }
  if (compact && store == "train") "train_compact" else store
}

# Returns the tasks of a mids object, also if made by an older version
get.tasks <- function(obj) {
  if (!is.null(obj$tasks)) {
    return(obj$tasks)
  }
  vars <- unique(unlist(obj$blocks))
  stats::setNames(rep("impute", length(vars)), vars)
}

# Compact objects have no data and no imputations
check.not.compact <- function(...) {
  for (obj in list(...)) {
    if (is.mids(obj) && identical(obj$store, "train_compact")) {
      stop(
        "A compact mids object has no data and imputations. ",
        "Use `compact = FALSE` to keep these.",
        call. = FALSE
      )
    }
  }
  invisible(NULL)
}
