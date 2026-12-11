context("Circular One Sample")

options <- jaspTools::analysisOptions("CircularStatisticsOneSampleTests")
options$.meta <- list(splitVariable = list(shouldEncode = TRUE), variables = list(shouldEncode = TRUE))
options$raoAlpha <- "0.01"
options$vonMisesCheckAlpha <- "0.01"
options$modifiedRayleigh <- TRUE
options$rayleigh <- TRUE
options$splitVariable <- "Month"
options$variables <- "WindDirection"
options$vonMisesCheck <- TRUE
options$customPeriod <- 360
options$period <- "custom"
set.seed(1)
results <- jaspTools::runAnalysis("CircularStatisticsOneSampleTests", "ElNino.csv", options)


test_that("Uniformity Tests table results match", {
  table <- results[["results"]][["oneSampleTable"]]
  jaspTools::expect_snapshot_table(table, "uniformity-tests")
})

test_that("Von Mises Assumption Check table results match", {
  table <- results[["results"]][["vonMisesCheckTable"]]
  jaspTools::expect_snapshot_table(table, "von-mises-assumption-check")
})


test_that("Von Mises Assumption Check catches too concentrated data", {
  options <- jaspTools::analysisOptions("CircularStatisticsOneSampleTests")
  options$.meta <- list(splitVariable = list(shouldEncode = TRUE), variables = list(shouldEncode = TRUE))
  options$raoAlpha <- "0.01"
  options$vonMisesCheckAlpha <- "0.01"
  options$customPeriod <- 360
  options$period <- "custom"
  options$variables <- "contGamma"
  options$vonMisesCheck <- TRUE

  set.seed(1)
  results <- jaspTools::runAnalysis("CircularStatisticsOneSampleTests", "test.csv", options)

  testthat::skip_on_os(c("windows", "linux"))
  errorMessage <- results[["results"]][["errorMessage"]]
  testthat::expect_identical(errorMessage,
                             "The following problem(s) occurred while running the analysis:<ul><li>The data of the variable contGamma exceeds the tolerance for the concentration. The data shows almost zero variance. Did you maybe specify the wrong period?</li></ul>")
})