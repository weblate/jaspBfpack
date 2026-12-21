context("BFpack Regression")

options <- list(
  bfType = "adjusted",
  ciLevel = 0.95,
  estimatesTable = TRUE,
  complement = TRUE,
  predictors = c("adverts", "airplay", "attract"),
  predictors.types = rep("scale", 3),
  dependent = "sales",
  logScale = FALSE,
  manualHypotheses = list(
    list(hypothesisText = "adverts = airplay = attract", priorProbManual = "2", includeHypothesis = TRUE, value = "#"),
    list(hypothesisText = "adverts < airplay < attract", priorProbManual = "1", includeHypothesis = TRUE, value = "#2")
  ),
  manualPlots = TRUE,
  priorProbComplement = "1",
  seed = 100,
  tablesManualHypothesesComputationBfs = TRUE,
  priorProbStandard = "1",
  priorProbStandard2 = "0",
  priorProbStandard3 = "1",
  tablesStandardHypothesesViewBfs = FALSE,
  excludeIntercept = FALSE,
  standardize = FALSE
)

set.seed(1)
results <- jaspTools::runAnalysis("bfpackRegressionLinear", testthat::test_path("sales.csv"), options, makeTests = F)


test_that("Coefficients table results match", {
  table <- results[["results"]][["bfpackContainer"]][["collection"]][["bfpackContainer_resultsContainer"]][["collection"]][["bfpackContainer_resultsContainer_estimatesTable"]]
  jaspTools::expect_snapshot_table(table, "coefficients")
})

test_that("Estimates Table results match", {
  table <- results[["results"]][["bfpackContainer"]][["collection"]][["bfpackContainer_resultsContainer"]][["collection"]][["bfpackContainer_resultsContainer_estimatesTable"]]
  jaspTools::expect_snapshot_table(table, "estimates-2")
})

test_that("Manual hypotheses legend table results match", {
  table <- results[["results"]][["bfpackContainer"]][["collection"]][["bfpackContainer_resultsContainer"]][["collection"]][["bfpackContainer_resultsContainer_legendTable"]]
  jaspTools::expect_snapshot_table(table, "manual-hypotheses-legend-2")
})

test_that("Posterior probabilities when testing individual parameters table results match", {
  table <- results[["results"]][["bfpackContainer"]][["collection"]][["bfpackContainer_parameterTable"]]
  jaspTools::expect_snapshot_table(table, "posterior-probabilities-when-testing-individual-parameters-2")
})

test_that("Posterior probabilities plot matches", {
  plotName <- results[["results"]][["bfpackContainer"]][["collection"]][["bfpackContainer_probabilitiesPlotContainer"]][["collection"]][["bfpackContainer_probabilitiesPlotContainer_postPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "posterior-probabilities")
})

test_that("Prior probabilities plot matches", {
  plotName <- results[["results"]][["bfpackContainer"]][["collection"]][["bfpackContainer_probabilitiesPlotContainer"]][["collection"]][["bfpackContainer_probabilitiesPlotContainer_priorPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "prior-probabilities")
})

test_that("Evidence matrix (BFs) table results match", {
  table <- results[["results"]][["bfpackContainer"]][["collection"]][["bfpackContainer_resultsContainer"]][["collection"]][["bfpackContainer_resultsContainer_matrixTable"]]
  jaspTools::expect_snapshot_table(table, "evidence-matrix-b-fs-2")
})

test_that("Posterior model probability table results match", {
  table <- results[["results"]][["bfpackContainer"]][["collection"]][["bfpackContainer_resultsContainer"]][["collection"]][["bfpackContainer_resultsContainer_postTable"]]
  jaspTools::expect_snapshot_table(table, "posterior-model-probability-2")
})

test_that("Specification table results match", {
  table <- results[["results"]][["bfpackContainer"]][["collection"]][["bfpackContainer_resultsContainer"]][["collection"]][["bfpackContainer_resultsContainer_specTable"]]
  jaspTools::expect_snapshot_table(table, "specification")
})



# multivariate regression
options <- list(
    bfType = "fractional",
    ciLevel = 0.95,
    complement = TRUE,
    predictors = "contcor1",
    dependent = c("contNormal", "contGamma"),
    estimatesTable = TRUE,
    interactionTerms = list(),
    iterationsEstimation = 5000,
    logScale = FALSE,
    manualPlots = FALSE,
    manualHypotheses = list(
      list(
        hypothesisText = "contcor1_on_contNormal > contcor1_on_contGamma",
        includeHypothesis = TRUE,
        priorProbManual = "1",
        value = "#"
      )
    ),
    muValue = 0,
    priorProbComplement = "1",
    priorProbStandard = "2",
    priorProbStandard2 = "1",
    priorProbStandard3 = "1",
    seed = 100,
    tablesManualHypothesesComputationBfs = FALSE,
    tablesStandardHypothesesViewBfs = FALSE,
    excludeIntercept = FALSE,
    standardize = FALSE
  )

set.seed(1)
results <- jaspTools::runAnalysis("bfpackRegressionLinear", "debug.csv", options, makeTests = F)


test_that("Estimates Table results match", {
  table <- results[["results"]][["bfpackContainer"]][["collection"]][["bfpackContainer_resultsContainer"]][["collection"]][["bfpackContainer_resultsContainer_estimatesTable"]]
  jaspTools::expect_snapshot_table(table, "estimates")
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



# standardization
options <- list(
  bfType = "adjusted",
  ciLevel = 0.95,
  estimatesTable = TRUE,
  complement = TRUE,
  predictors = c("adverts", "airplay", "attract"),
  predictors.types = rep("scale", 3),
  dependent = "sales",
  logScale = FALSE,
  manualHypotheses = list(
    list(hypothesisText = "", priorProbManual = "2", includeHypothesis = FALSE, value = "#"),
    list(hypothesisText = "", priorProbManual = "1", includeHypothesis = FALSE, value = "#2")
  ),
  manualPlots = FALSE,
  priorProbComplement = "1",
  seed = 100,
  tablesManualHypothesesComputationBfs = TRUE,
  priorProbStandard = "1",
  priorProbStandard2 = "0",
  priorProbStandard3 = "1",
  tablesStandardHypothesesViewBfs = FALSE,
  excludeIntercept = FALSE,
  standardize = TRUE
)

set.seed(1)
results <- jaspTools::runAnalysis("bfpackRegressionLinear", testthat::test_path("sales.csv"), options, makeTests = F)

test_that("Posterior Probabilities Testing Standard Hypotheses table results match", {
  table <- results[["results"]][["bfpackContainer"]][["collection"]][["bfpackContainer_parameterTable"]]
  jaspTools::expect_snapshot_table(table, "posterior-probabilities-testing-standard-hypotheses")
})

test_that("Estimates Table results match", {
  table <- results[["results"]][["bfpackContainer"]][["collection"]][["bfpackContainer_resultsContainer"]][["collection"]][["bfpackContainer_resultsContainer_estimatesTable"]]
  jaspTools::expect_snapshot_table(table, "estimates-3")
})
