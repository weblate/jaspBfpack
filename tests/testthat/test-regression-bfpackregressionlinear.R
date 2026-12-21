test_that("Regression uses the literal outcome name even when it resembles a function call", {
  options <- jaspTools::analysisOptions("bfpackRegressionLinear")
  options$dependent <- "Score (alt)"
  options$predictors <- c("X", "Z")
  options$estimatesTable <- TRUE
  set.seed(1)
  data <- data.frame(X = rnorm(40), Z = rnorm(40))
  data[["Score (alt)"]] <- 2 * data$X - data$Z + rnorm(40)
  expected <- stats::coef(stats::lm(`Score (alt)` ~ X + Z, data))

  result <- jaspTools::runAnalysis("bfpackRegressionLinear", data, options)
  tables <- result$results$bfpackContainer$collection$bfpackContainer_resultsContainer$collection
  estimates <- tables$bfpackContainer_resultsContainer_estimatesTable$data
  expect_equal(vapply(estimates, function(row) row$mean, numeric(1)), unname(expected))
})

test_that("Regression uses both literal predictor names in an interaction", {
  options <- jaspTools::analysisOptions("bfpackRegressionLinear")
  options$dependent <- "Y"
  options$predictors <- c("X", "Ratio:large")
  options$interactionTerms <- list(list(value = "X:Ratio:large", includeInteractionEffect = TRUE))
  options$estimatesTable <- TRUE
  set.seed(1)
  data <- data.frame(X = rnorm(40), Y = rnorm(40))
  data[["Ratio:large"]] <- rnorm(40)
  expected <- stats::coef(stats::lm(Y ~ X * `Ratio:large`, data))

  result <- jaspTools::runAnalysis("bfpackRegressionLinear", data, options)
  tables <- result$results$bfpackContainer$collection$bfpackContainer_resultsContainer$collection
  estimates <- tables$bfpackContainer_resultsContainer_estimatesTable$data
  expect_equal(vapply(estimates, function(row) row$mean, numeric(1)), unname(expected))
})

test_that("Ambiguous interaction labels cannot silently select a different pair", {
  options <- jaspTools::analysisOptions("bfpackRegressionLinear")
  options$dependent <- "Y"
  options$predictors <- c("a", "b:c", "a:b", "c")
  options$interactionTerms <- list(list(value = "a:b:c", includeInteractionEffect = TRUE))
  set.seed(1)
  data <- as.data.frame(matrix(rnorm(200), ncol = 5))
  names(data) <- c("Y", options$predictors)

  result <- jaspTools::runAnalysis("bfpackRegressionLinear", data, options)
  expect_equal(result$status, "validationError")
})
