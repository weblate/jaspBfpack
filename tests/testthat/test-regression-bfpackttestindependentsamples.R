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

test_that("Welch comparisons agree with posterior odds under equal prior weights", {
  set.seed(1)
  data <- data.frame(X = rnorm(40), group = factor(rep(c("A", "B"), each = 20)))
  options <- jaspTools::analysisOptions("bfpackTTestIndependentSamples")
  options$variables <- "X"
  options$groupingVariable <- "group"
  options$variances <- "unequal"
  options$muValue <- 0.5
  options$iterationsBayesFactor <- 10000
  options$priorProbStandard <- "1"
  options$priorProbStandard2 <- "1"
  options$priorProbStandard3 <- "1"
  options$tablesStandardHypothesesViewBfs <- TRUE

  for (logScale in c(FALSE, TRUE)) {
    options$logScale <- logScale
    set.seed(1)
    result <- jaspTools::runAnalysis("bfpackTTestIndependentSamples", data, options)
    tables <- result$results$bfpackContainer$collection
    row <- tables$bfpackContainer_parameterTable$data[[1]]
    probabilities <- c(row$equal, row$smaller, row$larger)
    expected <- max(probabilities) / probabilities
    bf <- tables$bfpackContainer_stdBfTable$data[[1]]
    actual <- as.numeric(c(bf$bf0, bf$bf1, bf$bf2))
    if (logScale) {
      expect_equal(actual, log(expected))
    } else {
      expected[expected == 1] <- NA_real_
      expect_equal(actual, expected)
    }
  }
})
