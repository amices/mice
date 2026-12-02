obtain.design <- function(data, formula = ~.) {
  data <- center.posix(data)
  mf <- model.frame(formula, data = data, na.action = na.pass)
  model.matrix(formula, data = mf)
}

# Replaces POSIXct and POSIXlt columns by their centered number of seconds.
# As seconds since 1970 (about 1e9), a date-time predictor that varies by
# minutes or hours is almost collinear with the intercept, so the predictor
# matrix cannot be inverted (#817). Centering changes only the intercept.
# Date and difftime columns are left as they are: their numbers are small.
center.posix <- function(data) {
  for (v in names(data)) {
    if (inherits(data[[v]], c("POSIXct", "POSIXlt"))) {
      z <- as.numeric(as.POSIXct(data[[v]]))
      data[[v]] <- z - mean(z, na.rm = TRUE)
    }
  }
  data
}
