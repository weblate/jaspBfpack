test_that("Binary logistic regression rejects complete separation before computing Bayes factors", {
  options <- jaspTools::analysisOptions("bfpackRegressionLogistic")
  options$dependent <- "response"
  options$predictors <- "x"
  x <- rep(c(-1, 1), 20)
  data <- data.frame(x = x, response = factor(x > 0))
  result <- jaspTools::runAnalysis("bfpackRegressionLogistic", data, options)
  expect_equal(result$status, "validationError")
  expect_match(result$results$errorMessage, "separation")
})
