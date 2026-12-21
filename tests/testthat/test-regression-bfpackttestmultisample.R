test_that("The multivariate t-test forwards the selected BF iteration count", {
  # BFpack 1.6.3 ignores iter for mvt_test, so check the call at the package boundary.
  original <- BFpack::BF
  received <- NULL
  testthat::local_mocked_bindings(
    BF = function(x, ...) {
      if (inherits(x, "mvt_test"))
        received <<- list(...)[["iter"]]
      original(x, ...)
    },
    .package = "BFpack"
  )
  set.seed(1)
  data <- data.frame(X = rnorm(40), Y = rnorm(40))
  options <- jaspTools::analysisOptions("bfpackTTestMultiSample")
  options$variables <- c("X", "Y")
  options$testValues <- lapply(options$variables, function(v) list(value = v, testValue = 0))
  options$iterationsBayesFactor <- 4321
  result <- jaspTools::runAnalysis("bfpackTTestMultiSample", data, options)
  expect_equal(result$status, "complete")
  expect_equal(received, 4321)
})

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
