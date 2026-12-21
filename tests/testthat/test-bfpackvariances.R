context("BFpack Variances")


options <- list(
  bfType = "fractional",
  ciLevel = 0.95,
  complement = TRUE,
  estimatesTable = TRUE,
  groupingVariable = "facGender",
  groupingVariable.types = "nominal",
  interactionTerms = list(),
  iterationsBayesFactor = 10000,
  iterationsEstimation = 5000,
  logScale = FALSE,
  manualHypotheses = list(
    list(
      hypothesisText = "",
      includeHypothesis = FALSE,
      priorProbManual = "1",
      value = "#"
    )
  ),
  tablesManualHypothesesComputationBfs = FALSE,
  manualPlots = FALSE,
  muValue = 0,
  plotHeight = 320,
  plotWidth = 480,
  priorPosteriorPlot = FALSE,
  priorPosteriorPlotAdditionalEstimationInfo = TRUE,
  priorPosteriorPlotAdditionalTestingInfo = TRUE,
  priorProbComplement = "1",
  priorProbInteractionNonZero = "1",
  priorProbInteractionZero = "1",
  priorProbMainNonZero = "1",
  priorProbMainZero = "1",
  priorProbStandard = "1",
  priorProbStandard2 = "1",
  priorProbStandard3 = "1",
  seed = 1,
  setSeed = FALSE,
  tablesStandardHypothesesViewBfs = FALSE,
  traceplot = FALSE,
  variables = "contNormal",
  variables.types = "scale",
  variances = "equal",
  standardize = FALSE
)

set.seed(1)
results <- runAnalysis("bfpackVariances", "debug.csv", options, makeTests = F)

test_that("Posterior Probabilities Testing Standard Hypotheses table results match", {
  table <- results[["results"]][["bfpackContainer"]][["collection"]][["bfpackContainer_parameterTable"]]
  jaspTools::expect_snapshot_table(table, "posterior-probabilities-testing-standard-hypotheses")
})

test_that("Estimates Table results match", {
  table <- results[["results"]][["bfpackContainer"]][["collection"]][["bfpackContainer_resultsContainer"]][["collection"]][["bfpackContainer_resultsContainer_estimatesTable"]]
  jaspTools::expect_snapshot_table(table, "estimates")
})
