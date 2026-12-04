context("Library: JASP Webpage Visits")

# This test file was auto-generated from a JASP example file.
# The JASP file is stored in the module's inst/examples/ folder.

test_that("Prophet results match", {

  # Run the R syntax of analysis 1 of the JASP example file on the data of the file
  jaspFile <- testthat::test_path("..", "..", "inst", "examples", "JASP Webpage Visits.jasp")
  set.seed(1)
  results <- jaspTools::runAnalysisSyntax(jaspFile = jaspFile, jaspProphet::Prophet(
          data = NULL,
          version = "0.96.3",
          changePointTable = TRUE,
          crossValidation = TRUE,
          crossValidationHorizon = 14,
          crossValidationInitial = 42,
          crossValidationPeriod = 7,
          dependent = ~ visits,
          forecastPlotOverall = TRUE,
          forecastPlotOverallChangepoints = TRUE,
          forecastPlotOverallDataPoints = TRUE,
          forecastPlotTrend = TRUE,
          forecastPlotTrendChangepoints = TRUE,
          historyPlot = TRUE,
          historyPlotType = "line",
          maxChangepoints = 2,
          mcmcSamples = 2000,
          performanceMetrics = TRUE,
          performanceMetricsMape = TRUE,
          performanceMetricsMse = FALSE,
          periodicalPredictionNumber = 14,
          posteriorPlot = TRUE,
          seasonalities = list(list(fourierOrder = 3, mode = "multiplicative", name = "Weekly", period = 7, unit = "days", value = "#")),
          seasonalityPlots = list(types = "unknown", value = "Weekly"),
          time = ~ date))

  plotName <- results[["results"]][["historyPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-1_figure-1_history-plot")

  table <- results[["results"]][["prophetMainContainer"]][["collection"]][["prophetMainContainer_prophetChangePointTable"]][["data"]]
  jaspTools::expect_equal_tables(table,
    list("2020-04-25", -1.12482643175549, -0.977221082260108, 0.0783096430351986,
     -0.817490196612033, "2020-08-13", 2.1596142932428, 2.45107690622639,
     0.144871489318141, 2.72694199091374))

  plotName <- results[["results"]][["prophetMainContainer"]][["collection"]][["prophetMainContainer_prophetForecastPlots"]][["collection"]][["prophetMainContainer_prophetForecastPlots_prophetOverallForecastPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-1_figure-2_overall")

  plotName <- results[["results"]][["prophetMainContainer"]][["collection"]][["prophetMainContainer_prophetForecastPlots"]][["collection"]][["prophetMainContainer_prophetForecastPlots_prophetTrendForecastPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-1_figure-3_trend")

  table <- results[["results"]][["prophetMainContainer"]][["collection"]][["prophetMainContainer_prophetModelEvaluationTable"]][["data"]]
  jaspTools::expect_equal_tables(table,
    list(1, 0.111100131270629, 2, 0.116171730883695, 3, 0.105485794870437,
     4, 0.14772891044499, 5, 0.149888501084026, 6, 0.153978333564879,
     7, 0.176348651383123, 8, 0.159330848762423, 9, 0.153529193079367,
     10, 0.145940476731105, 11, 0.188994453453987, 12, 0.181288660926098,
     13, 0.195590976479437, 14, 0.207626386067495))

  plotName <- results[["results"]][["prophetMainContainer"]][["collection"]][["prophetMainContainer_prophetParameterPlots"]][["collection"]][["prophetMainContainer_prophetParameterPlots_prophetParameterPlotMarginal"]][["collection"]][["prophetMainContainer_prophetParameterPlots_prophetParameterPlotMarginal_k"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-1_figure-4_growth-rate")

  plotName <- results[["results"]][["prophetMainContainer"]][["collection"]][["prophetMainContainer_prophetParameterPlots"]][["collection"]][["prophetMainContainer_prophetParameterPlots_prophetParameterPlotMarginal"]][["collection"]][["prophetMainContainer_prophetParameterPlots_prophetParameterPlotMarginal_m"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-1_figure-5_offset")

  plotName <- results[["results"]][["prophetMainContainer"]][["collection"]][["prophetMainContainer_prophetParameterPlots"]][["collection"]][["prophetMainContainer_prophetParameterPlots_prophetParameterPlotMarginal"]][["collection"]][["prophetMainContainer_prophetParameterPlots_prophetParameterPlotMarginal_sigma_obs"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-1_figure-6_residual-variance")

  plotName <- results[["results"]][["prophetMainContainer"]][["collection"]][["prophetMainContainer_prophetSeasonalityPlots"]][["collection"]][["prophetMainContainer_prophetSeasonalityPlots_Weekly"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-1_figure-7_weekly")

  table <- results[["results"]][["prophetMainContainer"]][["collection"]][["prophetMainContainer_prophetTable"]][["data"]]
  jaspTools::expect_equal_tables(table,
    list(1707, 0.489213409322651, 0.58080363742885, "Growth rate (k)",
     1.00451523498893, 0.0447979172963983, 2479, 0.667927137514883,
     2040, 0.223365904036481, 0.246745642741957, "Offset (m)", 1.00265656251346,
     0.0120627564265889, 2553, 0.270472563856631, 4271, 0.0651814421317318,
     0.0715079423508126, "Residual variance (sigma)", 1.00081696852711,
     0.00335416118529418, 2998, 0.0782580122668707))

})

