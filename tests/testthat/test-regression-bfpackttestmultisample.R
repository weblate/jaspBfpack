test_that("The multivariate t-test rejects linearly dependent outcomes", {
  options <- jaspTools::analysisOptions("bfpackTTestMultiSample")
  options$variables <- c("first", "second")
  options$testValues <- lapply(options$variables, function(v) list(value = v, testValue = 0))
  for (second in list(1:15, 2 * (1:15) - 3)) {
    data <- data.frame(first = 1:15, second = second)
    result <- jaspTools::runAnalysis("bfpackTTestMultiSample", data, options)
    expect_equal(result$status, "validationError")
    expect_match(result$results$errorMessage, "positive-definite")
  }
})
