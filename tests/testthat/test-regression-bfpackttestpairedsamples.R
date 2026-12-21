test_that("The paired t-test rejects constant differences among complete pairs", {
  options <- jaspTools::analysisOptions("bfpackTTestPairedSamples")
  options$pair <- list(c("after", "before"))
  for (shift in c(0, 3)) {
    data <- data.frame(before = 1:12, after = c(1:11 + shift, NA))
    result <- jaspTools::runAnalysis("bfpackTTestPairedSamples", data, options)
    expect_equal(result$status, "validationError")
    expect_match(result$results$errorMessage, "paired differences")
  }
})

test_that("Subtraction roundoff does not turn a constant shift into a paired effect", {
  options <- jaspTools::analysisOptions("bfpackTTestPairedSamples")
  options$pair <- list(c("after", "before"))
  data <- data.frame(before = (1:12) / 10, after = (3:14) / 10)
  result <- jaspTools::runAnalysis("bfpackTTestPairedSamples", data, options)
  expect_equal(result$status, "validationError")
})
