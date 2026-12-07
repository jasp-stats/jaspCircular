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

  table <- results[["results"]][["circularDescriptivesTable"]][["data"]]
  jaspTools::expect_equal_tables(table,
    list("July", 256.660861072305, 0, 20, 0.449062608233807, "WindDirection",
     "August", 297.764156553961, 0, 20, 1.70812446425806, "WindDirection",
     "September", 146.636758210424, 0, 20, 0.928423790991417, "WindDirection"
    ))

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

  table <- results[["results"]][["oneWayAnovaTable"]][["data"]]
  jaspTools::expect_equal_tables(table,
    list(4, "Month", 4.78970330421412e-08, "Watson-Wheeler", 39.7873158803935
    ))

})

