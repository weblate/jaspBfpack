test_that("Log evidence of one is retained when comparing with the best hypothesis", {
  # Supply exact log factors so that the runner-up is exactly one log unit behind.
  testthat::local_mocked_bindings(
    BF = function(...) list(
      BFtu_exploratory = matrix(c(2, 1, -1), nrow = 1, dimnames = list("mu", NULL)),
      PHP_exploratory = matrix(c(0.7, 0.2, 0.1), nrow = 1, dimnames = list("mu", NULL))
    ),
    .package = "BFpack"
  )
  options <- jaspTools::analysisOptions("bfpackTTestOneSample")
  options$variables <- "X"
  options$logScale <- TRUE
  options$tablesStandardHypothesesViewBfs <- TRUE
  result <- jaspTools::runAnalysis("bfpackTTestOneSample", data.frame(X = 1:10), options)
  row <- result$results$bfpackContainer$collection$bfpackContainer_stdBfTable$data[[1]]
  expect_equal(row$bf0, 0)
  expect_equal(row$bf1, 1)
  expect_equal(row$bf2, 3)
})

test_that("Log Bayes factors leave manual posterior probabilities on the probability scale", {
  options <- jaspTools::analysisOptions("bfpackTTestOneSample")
  options$variables <- "X"
  options$manualHypotheses <- list(list(value = "#", hypothesisText = "mu > 0",
                                        priorProbManual = "1", includeHypothesis = TRUE))
  options$tablesManualHypothesesComputationBfs <- TRUE
  options$logScale <- TRUE
  set.seed(1)
  result <- jaspTools::runAnalysis("bfpackTTestOneSample", data.frame(X = -4:6), options)
  tables <- result$results$bfpackContainer$collection$bfpackContainer_resultsContainer$collection
  rows <- tables$bfpackContainer_resultsContainer_specTable$data
  post <- tables$bfpackContainer_resultsContainer_postTable$data
  expect_length(rows, 2)
  expect_equal(vapply(rows, function(row) row$PHP, numeric(1)), vapply(post, function(row) row$prob, numeric(1)))
})
