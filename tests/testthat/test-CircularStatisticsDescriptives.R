context("Circular Descriptives")

options <- jaspTools::analysisOptions("CircularStatisticsDescriptives")
options$.meta <- list(splitVariable = list(shouldEncode = TRUE), variables = list(shouldEncode = TRUE))
options$distributionPlot <- TRUE
options$distributionPlotHistogram <- TRUE
options$distributionPlotMeanVector <- TRUE
options$distributionPlotPointStack <- TRUE
options$splitVariable <- "Month"
options$variables <- "WindDirection"
options$customPeriod <- 360
options$period <- "custom"
set.seed(1)
results <- jaspTools::runAnalysis("CircularStatisticsDescriptives", "ElNino.csv", options)


test_that("August plot matches", {
  plotName <- results[["results"]][["Plots"]][["collection"]][["Plots_WindDirection"]][["collection"]][["Plots_WindDirection_August"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "august")
})

test_that("July plot matches", {
  plotName <- results[["results"]][["Plots"]][["collection"]][["Plots_WindDirection"]][["collection"]][["Plots_WindDirection_July"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "july")
})

test_that("September plot matches", {
  plotName <- results[["results"]][["Plots"]][["collection"]][["Plots_WindDirection"]][["collection"]][["Plots_WindDirection_September"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "september")
})

test_that("Circular Descriptives table results match", {
  table <- results[["results"]][["circularDescriptivesTable"]]
  jaspTools::expect_snapshot_table(table, "circular-descriptives")
})