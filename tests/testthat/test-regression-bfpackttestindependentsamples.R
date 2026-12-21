test_that("A nonzero pooled test value shifts only the standard hypotheses", {
  set.seed(1)
  data <- data.frame(X = rnorm(40), group = factor(rep(c("A", "B"), each = 20)))
  options <- jaspTools::analysisOptions("bfpackTTestIndependentSamples")
  options$variables <- "X"
  options$groupingVariable <- "group"
  options$variances <- "equal"
  options$estimatesTable <- TRUE
  options$tablesStandardHypothesesViewBfs <- TRUE
  options$manualHypotheses <- list(list(value = "#", hypothesisText = "difference > 0.1",
                                        priorProbManual = "1", includeHypothesis = TRUE))

  fit <- function(data, mu) {
    options$muValue <- mu
    set.seed(1)
    result <- jaspTools::runAnalysis("bfpackTTestIndependentSamples", data, options)
    tables <- result$results$bfpackContainer$collection
    details <- tables$bfpackContainer_resultsContainer$collection
    list(standard = tables$bfpackContainer_parameterTable$data,
         bfs = tables$bfpackContainer_stdBfTable$data,
         estimates = details$bfpackContainer_resultsContainer_estimatesTable$data,
         manual = details$bfpackContainer_resultsContainer_postTable$data)
  }

  for (mu in c(-0.5, 0.5)) {
    options$logScale <- mu < 0
    options$bfType <- if (mu < 0) "adjusted" else "fractional"
    shifted <- data
    shifted$X[shifted$group == "A"] <- shifted$X[shifted$group == "A"] - mu
    reference <- fit(shifted, 0)
    original <- fit(data, 0)
    tested <- fit(data, mu)
    expect_length(tested$standard, 1)
    expect_length(tested$bfs, 1)
    expect_length(tested$estimates, 1)
    expect_length(tested$manual, 2)
    expect_equal(tested$standard, reference$standard)
    expect_equal(tested$bfs, reference$bfs)
    expect_equal(tested$estimates, original$estimates)
    expect_equal(tested$manual, original$manual)
  }
})
