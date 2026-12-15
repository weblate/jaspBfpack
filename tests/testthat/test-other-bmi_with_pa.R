context("Other: bmi_with_pa")

# Built from the JASP example file in tests/testthat/jaspfiles/other/.
# Expected values are the analysis output at the time the test was written.

results1 <- runJaspFileAnalysis("bmi_with_pa.jasp", 1)
results2 <- runJaspFileAnalysis("bmi_with_pa.jasp", 2)
results3 <- runJaspFileAnalysis("bmi_with_pa.jasp", 3)
results4 <- runJaspFileAnalysis("bmi_with_pa.jasp", 4)
results5 <- runJaspFileAnalysis("bmi_with_pa.jasp", 5)
results6 <- runJaspFileAnalysis("bmi_with_pa.jasp", 6)
results7 <- runJaspFileAnalysis("bmi_with_pa.jasp", 7)

test_that("Analysis 1: Posterior Probabilities of the Standard Hypotheses table results match", {
  table <- results1[["results"]][["bfpackContainer"]][["collection"]][["bfpackContainer_parameterTable"]]
  jaspTools::expect_snapshot_table(table, "analysis-1-posterior-probabilities-of-the-standard-hypotheses")
})

test_that("Analysis 1: Estimates Table results match", {
  table <- results1[["results"]][["bfpackContainer"]][["collection"]][["bfpackContainer_resultsContainer"]][["collection"]][["bfpackContainer_resultsContainer_estimatesTable"]]
  jaspTools::expect_snapshot_table(table, "analysis-1-estimates")
})

test_that("Analysis 1: Manual Hypotheses Legend table results match", {
  table <- results1[["results"]][["bfpackContainer"]][["collection"]][["bfpackContainer_resultsContainer"]][["collection"]][["bfpackContainer_resultsContainer_legendTable"]]
  jaspTools::expect_snapshot_table(table, "analysis-1-manual-hypotheses-legend")
})

test_that("Analysis 1: Evidence Matrix (BFs) table results match", {
  table <- results1[["results"]][["bfpackContainer"]][["collection"]][["bfpackContainer_resultsContainer"]][["collection"]][["bfpackContainer_resultsContainer_matrixTable"]]
  jaspTools::expect_snapshot_table(table, "analysis-1-evidence-matrix-b-fs")
})

test_that("Analysis 1: Posterior Model Probability table results match", {
  table <- results1[["results"]][["bfpackContainer"]][["collection"]][["bfpackContainer_resultsContainer"]][["collection"]][["bfpackContainer_resultsContainer_postTable"]]
  jaspTools::expect_snapshot_table(table, "analysis-1-posterior-model-probability")
})

test_that("Analysis 1: Standard Hypotheses: View BFs table results match", {
  table <- results1[["results"]][["bfpackContainer"]][["collection"]][["bfpackContainer_stdBfTable"]]
  jaspTools::expect_snapshot_table(table, "analysis-1-standard-hypotheses-view-b-fs")
})

test_that("Analysis 2: Posterior Probabilities of the Standard Hypotheses table results match", {
  table <- results2[["results"]][["bfpackContainer"]][["collection"]][["bfpackContainer_parameterTable"]]
  jaspTools::expect_snapshot_table(table, "analysis-2-posterior-probabilities-of-the-standard-hypotheses")
})

test_that("Analysis 2: Manual Hypotheses Legend table results match", {
  table <- results2[["results"]][["bfpackContainer"]][["collection"]][["bfpackContainer_resultsContainer"]][["collection"]][["bfpackContainer_resultsContainer_legendTable"]]
  jaspTools::expect_snapshot_table(table, "analysis-2-manual-hypotheses-legend")
})

test_that("Analysis 2: Evidence Matrix (BFs) table results match", {
  table <- results2[["results"]][["bfpackContainer"]][["collection"]][["bfpackContainer_resultsContainer"]][["collection"]][["bfpackContainer_resultsContainer_matrixTable"]]
  jaspTools::expect_snapshot_table(table, "analysis-2-evidence-matrix-b-fs")
})

test_that("Analysis 2: Posterior Model Probability table results match", {
  table <- results2[["results"]][["bfpackContainer"]][["collection"]][["bfpackContainer_resultsContainer"]][["collection"]][["bfpackContainer_resultsContainer_postTable"]]
  jaspTools::expect_snapshot_table(table, "analysis-2-posterior-model-probability")
})

test_that("Analysis 3: Posterior Probabilities of the Standard Hypotheses table results match", {
  table <- results3[["results"]][["bfpackContainer"]][["collection"]][["bfpackContainer_parameterTable"]]
  jaspTools::expect_snapshot_table(table, "analysis-3-posterior-probabilities-of-the-standard-hypotheses")
})

test_that("Analysis 3: Manual Hypotheses Legend table results match", {
  table <- results3[["results"]][["bfpackContainer"]][["collection"]][["bfpackContainer_resultsContainer"]][["collection"]][["bfpackContainer_resultsContainer_legendTable"]]
  jaspTools::expect_snapshot_table(table, "analysis-3-manual-hypotheses-legend")
})

test_that("Analysis 3: Evidence Matrix (BFs) table results match", {
  table <- results3[["results"]][["bfpackContainer"]][["collection"]][["bfpackContainer_resultsContainer"]][["collection"]][["bfpackContainer_resultsContainer_matrixTable"]]
  jaspTools::expect_snapshot_table(table, "analysis-3-evidence-matrix-b-fs")
})

test_that("Analysis 3: Posterior Model Probability table results match", {
  table <- results3[["results"]][["bfpackContainer"]][["collection"]][["bfpackContainer_resultsContainer"]][["collection"]][["bfpackContainer_resultsContainer_postTable"]]
  jaspTools::expect_snapshot_table(table, "analysis-3-posterior-model-probability")
})

test_that("Analysis 4: Posterior Probabilities of the Standard Hypotheses table results match", {
  table <- results4[["results"]][["bfpackContainer"]][["collection"]][["bfpackContainer_parameterTable"]]
  jaspTools::expect_snapshot_table(table, "analysis-4-posterior-probabilities-of-the-standard-hypotheses")
})

test_that("Analysis 4: Manual Hypotheses Legend table results match", {
  table <- results4[["results"]][["bfpackContainer"]][["collection"]][["bfpackContainer_resultsContainer"]][["collection"]][["bfpackContainer_resultsContainer_legendTable"]]
  jaspTools::expect_snapshot_table(table, "analysis-4-manual-hypotheses-legend")
})

test_that("Analysis 4: Evidence Matrix (BFs) table results match", {
  table <- results4[["results"]][["bfpackContainer"]][["collection"]][["bfpackContainer_resultsContainer"]][["collection"]][["bfpackContainer_resultsContainer_matrixTable"]]
  jaspTools::expect_snapshot_table(table, "analysis-4-evidence-matrix-b-fs")
})

test_that("Analysis 4: Posterior Model Probability table results match", {
  table <- results4[["results"]][["bfpackContainer"]][["collection"]][["bfpackContainer_resultsContainer"]][["collection"]][["bfpackContainer_resultsContainer_postTable"]]
  jaspTools::expect_snapshot_table(table, "analysis-4-posterior-model-probability")
})

test_that("Analysis 5: Posterior Probabilities of the Standard Hypotheses table results match", {
  table <- results5[["results"]][["bfpackContainer"]][["collection"]][["bfpackContainer_parameterTable"]]
  jaspTools::expect_snapshot_table(table, "analysis-5-posterior-probabilities-of-the-standard-hypotheses")
})

test_that("Analysis 5: Manual Hypotheses Legend table results match", {
  table <- results5[["results"]][["bfpackContainer"]][["collection"]][["bfpackContainer_resultsContainer"]][["collection"]][["bfpackContainer_resultsContainer_legendTable"]]
  jaspTools::expect_snapshot_table(table, "analysis-5-manual-hypotheses-legend")
})

test_that("Analysis 5: Evidence Matrix (BFs) table results match", {
  table <- results5[["results"]][["bfpackContainer"]][["collection"]][["bfpackContainer_resultsContainer"]][["collection"]][["bfpackContainer_resultsContainer_matrixTable"]]
  jaspTools::expect_snapshot_table(table, "analysis-5-evidence-matrix-b-fs")
})

test_that("Analysis 5: Posterior Model Probability table results match", {
  table <- results5[["results"]][["bfpackContainer"]][["collection"]][["bfpackContainer_resultsContainer"]][["collection"]][["bfpackContainer_resultsContainer_postTable"]]
  jaspTools::expect_snapshot_table(table, "analysis-5-posterior-model-probability")
})

test_that("Analysis 6: Posterior Probabilities of the Standard Hypotheses table results match", {
  table <- results6[["results"]][["bfpackContainer"]][["collection"]][["bfpackContainer_parameterTable"]]
  jaspTools::expect_snapshot_table(table, "analysis-6-posterior-probabilities-of-the-standard-hypotheses")
})

test_that("Analysis 6: Manual Hypotheses Legend table results match", {
  table <- results6[["results"]][["bfpackContainer"]][["collection"]][["bfpackContainer_resultsContainer"]][["collection"]][["bfpackContainer_resultsContainer_legendTable"]]
  jaspTools::expect_snapshot_table(table, "analysis-6-manual-hypotheses-legend")
})

test_that("Analysis 6: Evidence Matrix (BFs) table results match", {
  table <- results6[["results"]][["bfpackContainer"]][["collection"]][["bfpackContainer_resultsContainer"]][["collection"]][["bfpackContainer_resultsContainer_matrixTable"]]
  jaspTools::expect_snapshot_table(table, "analysis-6-evidence-matrix-b-fs")
})

test_that("Analysis 6: Posterior Model Probability table results match", {
  table <- results6[["results"]][["bfpackContainer"]][["collection"]][["bfpackContainer_resultsContainer"]][["collection"]][["bfpackContainer_resultsContainer_postTable"]]
  jaspTools::expect_snapshot_table(table, "analysis-6-posterior-model-probability")
})

test_that("Analysis 7: Posterior Probabilities of the Standard Hypotheses table results match", {
  table <- results7[["results"]][["bfpackContainer"]][["collection"]][["bfpackContainer_parameterTable"]]
  jaspTools::expect_snapshot_table(table, "analysis-7-posterior-probabilities-of-the-standard-hypotheses")
})

test_that("Analysis 7: Manual Hypotheses Legend table results match", {
  table <- results7[["results"]][["bfpackContainer"]][["collection"]][["bfpackContainer_resultsContainer"]][["collection"]][["bfpackContainer_resultsContainer_legendTable"]]
  jaspTools::expect_snapshot_table(table, "analysis-7-manual-hypotheses-legend")
})

test_that("Analysis 7: Evidence Matrix (BFs) table results match", {
  table <- results7[["results"]][["bfpackContainer"]][["collection"]][["bfpackContainer_resultsContainer"]][["collection"]][["bfpackContainer_resultsContainer_matrixTable"]]
  jaspTools::expect_snapshot_table(table, "analysis-7-evidence-matrix-b-fs")
})

test_that("Analysis 7: Posterior Model Probability table results match", {
  table <- results7[["results"]][["bfpackContainer"]][["collection"]][["bfpackContainer_resultsContainer"]][["collection"]][["bfpackContainer_resultsContainer_postTable"]]
  jaspTools::expect_snapshot_table(table, "analysis-7-posterior-model-probability")
})

