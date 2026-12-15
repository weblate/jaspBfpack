context("Other: multivariate_Ranehilletal2015")

# Built from the JASP example file in tests/testthat/jaspfiles/other/.
# Expected values are the analysis output at the time the test was written.

results <- runJaspFileAnalysis("multivariate_Ranehilletal2015.jasp")

test_that("Posterior Probabilities for Main Effects table results match", {
  table <- results[["results"]][["bfpackContainer"]][["collection"]][["bfpackContainer_mainEffectsTable"]]
  jaspTools::expect_snapshot_table(table, "posterior-probabilities-for-main-effects")
})

test_that("Posterior Probabilities of the Standard Hypotheses table results match", {
  table <- results[["results"]][["bfpackContainer"]][["collection"]][["bfpackContainer_parameterTable"]]
  jaspTools::expect_snapshot_table(table, "posterior-probabilities-of-the-standard-hypotheses")
})

test_that("Manual Hypotheses Legend table results match", {
  table <- results[["results"]][["bfpackContainer"]][["collection"]][["bfpackContainer_resultsContainer"]][["collection"]][["bfpackContainer_resultsContainer_legendTable"]]
  jaspTools::expect_snapshot_table(table, "manual-hypotheses-legend")
})

test_that("Evidence Matrix (BFs) table results match", {
  table <- results[["results"]][["bfpackContainer"]][["collection"]][["bfpackContainer_resultsContainer"]][["collection"]][["bfpackContainer_resultsContainer_matrixTable"]]
  jaspTools::expect_snapshot_table(table, "evidence-matrix-b-fs")
})

test_that("Posterior Model Probability table results match", {
  table <- results[["results"]][["bfpackContainer"]][["collection"]][["bfpackContainer_resultsContainer"]][["collection"]][["bfpackContainer_resultsContainer_postTable"]]
  jaspTools::expect_snapshot_table(table, "posterior-model-probability")
})

