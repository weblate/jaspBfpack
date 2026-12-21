test_that("The multivariate t-test ignores the iteration count in saved options", {
  # Constraints on a single row of means do not use BFpack's matrix Student sampler.
  original <- BFpack::BF
  received <- "not called"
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
  expect_null(received)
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

test_that("Multivariate t-test reverses evidence on both the raw and log scales", {
  set.seed(1)
  data <- data.frame(X = rnorm(40), Y = rnorm(40))
  options <- jaspTools::analysisOptions("bfpackTTestMultiSample")
  options$variables <- c("X", "Y")
  options$testValues <- lapply(options$variables, function(v) list(value = v, testValue = 0))
  options$tablesStandardHypothesesViewBfs <- TRUE

  for (logScale in c(FALSE, TRUE)) {
    options$logScale <- logScale
    set.seed(1)
    result <- jaspTools::runAnalysis("bfpackTTestMultiSample", data, options)
    row <- result$results$bfpackContainer$collection$bfpackContainer_stdBfTable$data[[1]]
    expect_equal(row$bf2, if (logScale) -row$bf1 else 1 / row$bf1)
  }
})
