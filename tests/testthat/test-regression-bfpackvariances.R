test_that("The variance test reverses evidence on both the raw and log scales", {
  set.seed(1)
  data <- data.frame(X = rnorm(40), group = factor(rep(c("A", "B"), each = 20)))
  options <- jaspTools::analysisOptions("bfpackVariances")
  options$variables <- "X"
  options$groupingVariable <- "group"
  options$tablesStandardHypothesesViewBfs <- TRUE

  for (logScale in c(FALSE, TRUE)) {
    options$logScale <- logScale
    set.seed(1)
    result <- jaspTools::runAnalysis("bfpackVariances", data, options)
    row <- result$results$bfpackContainer$collection$bfpackContainer_stdBfTable$data[[1]]
    expect_equal(row$bf2, if (logScale) -row$bf1 else 1 / row$bf1)
  }
})
