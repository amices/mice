test_that("HTML chunks can highlight one completed data set", {
  skip_if_not_installed("knitr")
  skip_if_not_installed("htmltools")

  data <- data.frame(
    score = c(NA, 2, 3, 4, 5, 6),
    label = factor(c("<b>", "a", "b", "<b>", "b", "a")),
    skip = c(NA, 1, 3, 6, 10, 15)
  )
  where <- is.na(data)
  where[2L, "score"] <- TRUE
  where[1L, "skip"] <- FALSE
  imp <- mice(data, m = 2, maxit = 0, where = where, print = FALSE, seed = 1)
  imp$imp$score[[1L]] <- c(21, 22)
  imp$imp$score[[2L]] <- c(31, 32)
  names(imp$data)[2L] <- "<label>"

  old <- knitr::opts_knit$get("rmarkdown.pandoc.to")
  on.exit(knitr::opts_knit$set(rmarkdown.pandoc.to = old))
  knitr::opts_knit$set(rmarkdown.pandoc.to = "html")
  value <- knitr::knit_print(imp, options = list(mice.imputation = 2))
  expect_s3_class(value, "knit_asis")
  highlights <- regmatches(value, gregexpr('<span[^>]+>[^<]*</span>', value))
  expect_equal(
    highlights[[1L]],
    c(
      '<span style="color: red" title="Imputed value">31</span>',
      '<span style="color: red" title="Imputed value">32</span>'
    )
  )
  expect_match(value, "&lt;b&gt;", fixed = TRUE)
  expect_match(value, "&lt;label&gt;", fixed = TRUE)
  expect_output(knitr::knit_print(imp), "Class: mids", fixed = TRUE)
  expect_error(
    knitr::knit_print(imp, options = list(mice.imputation = 2.5)),
    "single imputation number"
  )

  knitr::opts_knit$set(rmarkdown.pandoc.to = "latex")
  expect_output(
    knitr::knit_print(imp, options = list(mice.imputation = 2)),
    "Class: mids",
    fixed = TRUE
  )
})
