context("BFpack Logistic Regression")

options <-
  list(
    bfType = "adjusted",
    ciLevel = 0.95,
    estimatesTable = TRUE,
    complement = TRUE,
    predictors = c("contNormal", "contcor1"),
    dependent = "contBinom",
    interactionTerms = list(
      list(
        includeInteractionEffect = TRUE,
        value = "contNormal:contcor1"
      )
    ),
    iterationsEstimation = 5000,
    logScale = FALSE,
    manualHypotheses = list(
      list(
        hypothesisText = "contNormal:contcor1>-.5",
        priorProbManual = "1/2",
        includeHypothesis = TRUE,
        value = "#"
      )
    ),
    manualPlots = FALSE,
    priorProbComplement = "1/2",
    seed = 100,
    tablesManualHypothesesComputationBfs = FALSE,
    priorProbStandard = "1",
    priorProbStandard2 = "1",
    priorProbStandard3 = "1",
    tablesStandardHypothesesViewBfs = FALSE,
    excludeIntercept = FALSE,
    standardize = FALSE
  )

debug <- read.csv(system.file("jaspData", "debug.csv", package = "jaspTools", mustWork = TRUE))
dt <- debug[, c("contNormal", "contcor1", "contBinom")]
dt$contBinom <- as.factor(dt$contBinom)

set.seed(1)
results <- jaspTools::runAnalysis("bfpackRegressionLogistic", dt, options)

test_that("Coefficients table results match", {
  table <- results[["results"]][["bfpackContainer"]][["collection"]][["bfpackContainer_resultsContainer"]][["collection"]][["bfpackContainer_resultsContainer_estimatesTable"]]
  jaspTools::expect_snapshot_table(table, "coefficients")
})

test_that("Manual hypotheses legend table results match", {
  table <- results[["results"]][["bfpackContainer"]][["collection"]][["bfpackContainer_resultsContainer"]][["collection"]][["bfpackContainer_resultsContainer_legendTable"]]
  jaspTools::expect_snapshot_table(table, "manual-hypotheses-legend")
})

test_that("Posterior probabilities when testing individual parameters table results match", {
  table <- results[["results"]][["bfpackContainer"]][["collection"]][["bfpackContainer_parameterTable"]]
  jaspTools::expect_snapshot_table(table, "posterior-probabilities-when-testing-individual-parameters")
})

test_that("Evidence matrix (BFs) table results match", {
  table <- results[["results"]][["bfpackContainer"]][["collection"]][["bfpackContainer_resultsContainer"]][["collection"]][["bfpackContainer_resultsContainer_matrixTable"]]
  jaspTools::expect_snapshot_table(table, "evidence-matrix-b-fs")
})

test_that("Posterior model probability table results match", {
  table <- results[["results"]][["bfpackContainer"]][["collection"]][["bfpackContainer_resultsContainer"]][["collection"]][["bfpackContainer_resultsContainer_postTable"]]
  jaspTools::expect_snapshot_table(table, "posterior-model-probability")
})


# ordinal logistic regression
options <-
  list(
    bfType = "adjusted",
    ciLevel = 0.95,
    estimatesTable = TRUE,
    complement = TRUE,
    predictors = c("contNormal", "contcor1"),
    dependent = "facFive",
    interactionTerms = list(
      list(
        includeInteractionEffect = FALSE,
        value = "contNormal:contcor1"
      )
    ),
    iterationsEstimation = 5000,
    logScale = FALSE,
    manualHypotheses = list(
      list(
        hypothesisText = "",
        priorProbManual = "1/2",
        includeHypothesis = FALSE,
        value = "#"
      )
    ),
    manualPlots = FALSE,
    priorProbComplement = "1/2",
    seed = 100,
    tablesManualHypothesesComputationBfs = FALSE,
    priorProbStandard = "1",
    priorProbStandard2 = "1",
    priorProbStandard3 = "1",
    tablesStandardHypothesesViewBfs = FALSE,
    excludeIntercept = FALSE,
    standardize = FALSE
  )

debug <- read.csv(system.file("jaspData", "debug.csv", package = "jaspTools", mustWork = TRUE))
dt <- debug[, c("contNormal", "contcor1", "facFive")]
dt$facFive <- as.ordered(dt$facFive)

set.seed(1)
results <- jaspTools::runAnalysis("bfpackRegressionLogistic", dt, options, makeTests = F)

test_that("Posterior Probabilities Testing Standard Hypotheses table results match", {
  table <- results[["results"]][["bfpackContainer"]][["collection"]][["bfpackContainer_parameterTable"]]
  jaspTools::expect_snapshot_table(table, "posterior-probabilities-testing-standard-hypotheses")
})

test_that("Estimates Table results match", {
  table <- results[["results"]][["bfpackContainer"]][["collection"]][["bfpackContainer_resultsContainer"]][["collection"]][["bfpackContainer_resultsContainer_estimatesTable"]]
  jaspTools::expect_snapshot_table(table, "estimates")
})
