context("BFpack Independent t-Test")

options <-
  list(
    bfType = "fractional",
    ciLevel = 0.95,
    estimatesTable = FALSE,
    complement = FALSE,
    groupingVariable = "facExperim",
    groupingVariable.types = "nominal",
    interactionTerms = list(),
    variances = "unequal",
    iterationsBayesFactor = 1000000,
    iterationsEstimation = 5000,
    muValue = 0,
    logScale = TRUE,
    manualHypotheses = list(
      list(hypothesisText = "difference > 3", priorProbManual = "1/2", includeHypothesis = TRUE, value = "#"),
      list(hypothesisText = "difference < 0", priorProbManual = "1/2", includeHypothesis = TRUE, value = "#2"),
      list(hypothesisText = "difference < 3", priorProbManual = "1/2", includeHypothesis = TRUE, value = "#3")
    ),

    manualPlots = TRUE,
    priorProbComplement = "1/2",
    seed = 100,
    tablesManualHypothesesComputationBfs = TRUE,
    priorProbStandard = "1",
    priorProbStandard2 = "1",
    priorProbStandard3 = "1",
    variables = "contNormal",
    variables.types = "scale",
    standardize = FALSE,
    tablesStandardHypothesesViewBfs = FALSE
  )

debug <- read.csv(system.file("jaspData", "debug.csv", package = "jaspTools", mustWork = TRUE))
dt <- debug[, c("contNormal", "facExperim")]
dt$facExperim <- as.factor(dt$facExperim)
set.seed(1)
results <- jaspTools::runAnalysis("bfpackTTestIndependentSamples", dt, options, makeTests = F)

test_that("Manual hypotheses legend table results match", {
  table <- results[["results"]][["bfpackContainer"]][["collection"]][["bfpackContainer_resultsContainer"]][["collection"]][["bfpackContainer_resultsContainer_legendTable"]]
  jaspTools::expect_snapshot_table(table, "manual-hypotheses-legend")
})

test_that("Posterior probabilities when testing individual parameters table results match", {
  table <- results[["results"]][["bfpackContainer"]][["collection"]][["bfpackContainer_parameterTable"]]
  jaspTools::expect_snapshot_table(table, "posterior-probabilities-when-testing-individual-parameters")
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
  jaspTools::expect_snapshot_table(table, "evidence-matrix-b-fs")
})

test_that("Posterior model probability table results match", {
  table <- results[["results"]][["bfpackContainer"]][["collection"]][["bfpackContainer_resultsContainer"]][["collection"]][["bfpackContainer_resultsContainer_postTable"]]
  jaspTools::expect_snapshot_table(table, "posterior-model-probability")
})

test_that("Log BFs: Manual Hypotheses table results match", {
  table <- results[["results"]][["bfpackContainer"]][["collection"]][["bfpackContainer_resultsContainer"]][["collection"]][["bfpackContainer_resultsContainer_specTable"]]
  jaspTools::expect_snapshot_table(table, "log-b-fs-manual-hypotheses")
})
