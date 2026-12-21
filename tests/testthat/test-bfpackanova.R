context("BFpack ANOVA")

options <- list(
  estimatesTable = FALSE,
  complement = TRUE,
  logScale = FALSE,
  covariates = "facFive",
  dependent = "contNormal",
  fixedFactors = "facGender",
  bfType = "fractional",
  interactionTerms = list(
    list(includeInteractionEffect = TRUE, value = "facGender:facFive")
  ),
  manualHypotheses = list(
    list(
      hypothesisText = "facFive = facGenderf = facGenderm:facFive",
      priorProbManual = "1/2",
      includeHypothesis = TRUE,
      value = "#"
    )
  ),
  manualPlots = TRUE,
  priorProbComplement = "1/2",
  seed = 100,
  tablesManualHypothesesComputationBfs = FALSE,
  priorProbStandard = "1",
  priorProbStandard2 = "1",
  priorProbStandard3 = "1",
  priorProbInteractionNonZero = "1",
  priorProbInteractionZero = "1",
  priorProbMainNonZero = "1",
  priorProbMainZero = "1",
  iterationsBayesFactor = 10000,
  ciLevel = .95,
  standardize = FALSE,
  excludeIntercept = TRUE,
  tablesStandardHypothesesViewBfs = FALSE
  )

debug <- read.csv(system.file("jaspData", "debug.csv", package = "jaspTools", mustWork = TRUE))
dt <- debug[, c("contNormal", "facFive", "facGender")]
dt$facGender <- as.factor(dt$facGender)

set.seed(1)
results <- jaspTools::runAnalysis("bfpackAnova", dt, options)


test_that("Posterior probabilities for interaction effects table results match", {
  table <- results[["results"]][["bfpackContainer"]][["collection"]][["bfpackContainer_iaEffectsTable"]]
  jaspTools::expect_snapshot_table(table, "posterior-probabilities-for-interaction-effects")
})

test_that("Manual hypotheses legend table results match", {
  table <- results[["results"]][["bfpackContainer"]][["collection"]][["bfpackContainer_resultsContainer"]][["collection"]][["bfpackContainer_resultsContainer_legendTable"]]
  jaspTools::expect_snapshot_table(table, "manual-hypotheses-legend")
})

test_that("Posterior probabilities for main effects table results match", {
  table <- results[["results"]][["bfpackContainer"]][["collection"]][["bfpackContainer_mainEffectsTable"]]
  jaspTools::expect_snapshot_table(table, "posterior-probabilities-for-main-effects")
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


# manova
options <- list(
  bfType = "fractional",
  ciLevel = 0.95,
  estimatesTable = FALSE,
  complement = TRUE,
  covariates = list(),
  dependent = c("contNormal", "contGamma"),
  fixedFactors = "facExperim",
  interactionTerms = list(),
  iterationsEstimation = 5000,
  iterationsBayesFactor = 10000,
  logScale = FALSE,
  manualHypotheses = list(
    list(hypothesisText = "", priorProbManual = "1", includeHypothesis = FALSE, value = "#")
  ),
  plotHeight = 320,
  plotWidth = 480,
  manualPlots = TRUE,
  priorProbComplement = "1/2",
  seed = 100,
  tablesManualHypothesesComputationBfs = FALSE,
  priorProbStandard = "1",
  priorProbStandard2 = "1",
  priorProbStandard3 = "1",
  priorProbInteractionNonZero = "1",
  priorProbInteractionZero = "1",
  priorProbMainNonZero = "1",
  priorProbMainZero = "1",
  tablesStandardHypothesesViewBfs = FALSE,
  excludeIntercept = TRUE,
  standardize = FALSE
)

set.seed(1)
results <- jaspTools::runAnalysis("bfpackAnova", "debug.csv", options)

test_that("Posterior probabilities for main effects table results match", {
  table <- results[["results"]][["bfpackContainer"]][["collection"]][["bfpackContainer_mainEffectsTable"]]
  jaspTools::expect_snapshot_table(table, "posterior-probabilities-for-main-effects-2")
})

test_that("Posterior probabilities when testing individual parameters table results match", {
  table <- results[["results"]][["bfpackContainer"]][["collection"]][["bfpackContainer_parameterTable"]]
  jaspTools::expect_snapshot_table(table, "posterior-probabilities-when-testing-individual-parameters-2")
})


# check the main and interaction effect prior weight input

options <-
  list(
    bfType = "fractional",
    ciLevel = 0.95,
    complement = TRUE,
    covariates = "contcor1",
    dependent = "contNormal",
    estimatesTable = FALSE,
    fixedFactors = "contBinom",
    groupingVariable = "",
    interactionTerms = list(
      list(
        includeInteractionEffect = TRUE,
        value = "contBinom:contcor1"
      )
    ),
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
    muValue = 0,
    plotHeight = 320,
    plotWidth = 480,
    manualPlots = FALSE,
    priorProbComplement = "1",
    priorProbInteractionNonZero = "100",
    priorProbInteractionZero = "1",
    priorProbMainNonZero = "100",
    priorProbMainZero = "1",
    priorProbStandard = "2",
    priorProbStandard2 = "1",
    priorProbStandard3 = "1",
    seed = 100,
    tablesManualHypothesesComputationBfs = FALSE,
    tablesStandardHypothesesViewBfs = FALSE,
    standardize = FALSE,
    excludeIntercept = TRUE
  )

dt <- debug[, c("contNormal", "contcor1", "contBinom")]
dt$contBinom <- as.factor(dt$contBinom)

set.seed(1)
results <- jaspTools::runAnalysis("bfpackAnova", dt, options, makeTests = F)

test_that("Posterior probabilities for interaction effects table results match", {
  table <- results[["results"]][["bfpackContainer"]][["collection"]][["bfpackContainer_iaEffectsTable"]]
  jaspTools::expect_snapshot_table(table, "posterior-probabilities-for-interaction-effects-2")
})

test_that("Posterior probabilities for main effects table results match", {
  table <- results[["results"]][["bfpackContainer"]][["collection"]][["bfpackContainer_mainEffectsTable"]]
  jaspTools::expect_snapshot_table(table, "posterior-probabilities-for-main-effects-3")
})
