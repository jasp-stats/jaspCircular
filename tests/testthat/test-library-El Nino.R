context("Library: El Nino")

# This test file was auto-generated from a JASP example file.
# The JASP file is stored in the module's inst/examples/ folder.

test_that("CircularStatisticsDescriptives (analysis 1) results match", {

  # Run the R syntax of analysis 1 of the JASP example file on the data of the file
  jaspFile <- testthat::test_path("..", "..", "inst", "examples", "El Nino.jasp")
  set.seed(1)
  results <- jaspTools::runAnalysisSyntax(jaspFile = jaspFile, jaspCircular::CircularStatisticsDescriptives(
          data = NULL,
          version = "0.96.3",
          distributionPlot = TRUE,
          distributionPlotHistogram = TRUE,
          distributionPlotMeanVector = TRUE,
          distributionPlotPointStack = TRUE,
          period = "custom",
          splitVariable = ~ Month,
          variables = ~ WindDirection))

  plotName <- results[["results"]][["Plots"]][["collection"]][["Plots_WindDirection"]][["collection"]][["Plots_WindDirection_August"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-1_figure-1_august")

  plotName <- results[["results"]][["Plots"]][["collection"]][["Plots_WindDirection"]][["collection"]][["Plots_WindDirection_July"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-1_figure-2_july")

  plotName <- results[["results"]][["Plots"]][["collection"]][["Plots_WindDirection"]][["collection"]][["Plots_WindDirection_September"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-1_figure-3_september")

  snapshotTableNode <- results[["results"]][["circularDescriptivesTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-1-circular-descriptives")

})

test_that("CircularStatisticsMultipleSampleTests (analysis 2) results match", {

  # Run the R syntax of analysis 2 of the JASP example file on the data of the file
  jaspFile <- testthat::test_path("..", "..", "inst", "examples", "El Nino.jasp")
  set.seed(1)
  results <- jaspTools::runAnalysisSyntax(jaspFile = jaspFile, jaspCircular::CircularStatisticsMultipleSampleTests(
          data = NULL,
          version = "0.96.3",
          dependent = ~ WindDirection,
          fixedFactors = ~ Month,
          period = "custom"))

  snapshotTableNode <- results[["results"]][["oneWayAnovaTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-2-one-way-anova")

})

