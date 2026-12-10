# Expands tasks to a vector with one element per variable in blocks
check.tasks <- function(tasks, blocks) {
  vars <- unique(unlist(blocks))
  if (is.null(tasks)) {
    tasks <- "impute"
  }

  valid <- c("impute", "train", "fill")
  invalid <- setdiff(unique(tasks), valid)
  if (length(invalid) > 0L) {
    stop(
      "Invalid task(s): ",
      paste(invalid, collapse = ", "),
      ". Valid tasks are: ",
      paste(valid, collapse = ", "),
      ".",
      call. = FALSE
    )
  }

  if (length(tasks) == 1L && is.null(names(tasks))) {
    return(stats::setNames(rep(tasks, length(vars)), vars))
  }
  if (length(tasks) != length(vars)) {
    stop(
      "The length of `tasks` (",
      length(tasks),
      ") must match the number of variables in `blocks` (",
      length(vars),
      ").",
      call. = FALSE
    )
  }
  if (is.null(names(tasks))) {
    names(tasks) <- vars
  }
  notfound <- setdiff(names(tasks), vars)
  if (length(notfound) > 0L) {
    stop(
      "Variable(s) in `tasks` not found in `blocks`: ",
      paste(notfound, collapse = ", "),
      ".",
      call. = FALSE
    )
  }
  tasks[vars]
}

# Passive variables need no model. The same holds for variables that have
# no model and no cells to impute if the user asks to fill all variables.
edit.tasks <- function(tasks, blocks, method, where, models, scalar) {
  for (h in names(blocks)) {
    for (j in blocks[[h]]) {
      if (is.passive(method[h])) {
        tasks[j] <- "impute"
      }
      if (
        tasks[j] == "train" && method[h] == "" ||
          tasks[j] == "fill" &&
            scalar &&
            !j %in% names(models) &&
            !any(where[, j])
      ) {
        tasks[j] <- "impute"
      }
    }
  }
  tasks
}

# Checks whether the variables with task "train" can be trained
check.train <- function(tasks, data, blocks, method) {
  vars <- names(tasks)[tasks == "train"]
  if (length(vars) == 0L) {
    return(invisible(NULL))
  }
  time <- vapply(data, function(y) is.time(y) || inherits(y, "POSIXlt"), FALSE)
  if (any(time)) {
    stop(
      "Task 'train' does not support date and time variables: ",
      paste(names(data)[time], collapse = ", "),
      ".",
      call. = FALSE
    )
  }
  for (h in names(blocks)) {
    if (any(blocks[[h]] %in% vars) && !method[h] %in% train.methods()) {
      stop(
        "Method '",
        method[h],
        "' for block '",
        h,
        "' does not support tasks 'train' and 'fill'. Supported methods: ",
        paste(train.methods(), collapse = ", "),
        ".",
        call. = FALSE
      )
    }
  }
  invisible(NULL)
}

# Checks whether the variables with task "fill" can be filled
check.fill <- function(tasks, data, models) {
  vars <- names(tasks)[tasks == "fill"]
  if (length(vars) == 0L) {
    return(invisible(NULL))
  }
  if (is.null(models)) {
    stop(
      "Task 'fill' needs trained models. Set `models = trained$models`, ",
      "where `trained <- mice(..., tasks = \"train\")`.",
      call. = FALSE
    )
  }
  nomodel <- setdiff(vars, names(models))
  if (length(nomodel) > 0L) {
    stop(
      "No trained model for variable(s) with task 'fill': ",
      paste(nomodel, collapse = ", "),
      ".",
      call. = FALSE
    )
  }
  scan <- scan.newdata(data, models)
  bad <- scan$variable %in% vars & !scan$can_fill
  if (any(bad)) {
    stop(
      "The data do not match the model for variable(s): ",
      paste(scan$variable[bad], collapse = ", "),
      ". Use scan.newdata() to find the differences.",
      call. = FALSE
    )
  }
  invisible(NULL)
}
