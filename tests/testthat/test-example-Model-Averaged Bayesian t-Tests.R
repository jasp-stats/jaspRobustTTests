context("Example: Model-Averaged Bayesian t-Tests")
skip_on_os("mac") # MCMC sampling via Stan does not match across OS
# This test file was auto-generated from a JASP example file.
# The JASP file is stored in the module's examples/ folder.

test_that("BayesianModelAveragedTTest (analysis 1) results match", {

  # Load from JASP example file
  jaspFile <- testthat::test_path("..", "..", "examples", "Model-Averaged Bayesian t-Tests.jasp")
  opts <- jaspTools::analysisOptions(jaspFile)[[1]]
  dataset <- jaspTools::extractDatasetFromJASPFile(jaspFile)

  # Encode and run analysis
  encoded <- jaspTools:::encodeOptionsAndDataset(opts, dataset)
  set.seed(1)
  results <- jaspTools::runAnalysis("BayesianModelAveragedTTest", encoded$dataset, encoded$options, encodedDataset = TRUE)

  # manual tests for complete output, MCMC sampling via Stan does not match across OS, tests generated on windows
  expect_equal(results$status, "complete")
  skip_on_os(os = c("mac", "linux"))

  plotName <- results[["results"]][["diagnostics"]][["collection"]][["diagnostics_model4"]][["collection"]][["diagnostics_model4_delta"]][["collection"]][["diagnostics_model4_delta_autocorrelations"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-1_figure-1_")

  plotName <- results[["results"]][["diagnostics"]][["collection"]][["diagnostics_model4"]][["collection"]][["diagnostics_model4_delta"]][["collection"]][["diagnostics_model4_delta_samples"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-1_figure-2_")

  plotName <- results[["results"]][["diagnostics"]][["collection"]][["diagnostics_model4"]][["collection"]][["diagnostics_model4_delta"]][["collection"]][["diagnostics_model4_delta_trace"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-1_figure-3_")

  plotName <- results[["results"]][["diagnostics"]][["collection"]][["diagnostics_model4"]][["collection"]][["diagnostics_model4_rho"]][["collection"]][["diagnostics_model4_rho_autocorrelations"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-1_figure-4_")

  plotName <- results[["results"]][["diagnostics"]][["collection"]][["diagnostics_model4"]][["collection"]][["diagnostics_model4_rho"]][["collection"]][["diagnostics_model4_rho_samples"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-1_figure-5_")

  plotName <- results[["results"]][["diagnostics"]][["collection"]][["diagnostics_model4"]][["collection"]][["diagnostics_model4_rho"]][["collection"]][["diagnostics_model4_rho_trace"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-1_figure-6_")

  plotName <- results[["results"]][["estimatesPlots"]][["collection"]][["estimatesPlots_delta"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-1_figure-7_model-averaged-effect-size-estimate")

  plotName <- results[["results"]][["estimatesPlots"]][["collection"]][["estimatesPlots_rho"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-1_figure-8_model-averaged-heterogeneity-estimate-precision-allocation-")

  snapshotTableNode <- results[["results"]][["individualModels"]][["collection"]][["individualModels_model4"]][["collection"]][["individualModels_model4_tempCoef"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-1-individual-models-model4-temp-coef")

  snapshotTableNode <- results[["results"]][["individualModels"]][["collection"]][["individualModels_model4"]][["collection"]][["individualModels_model4_tempInfo"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-1-individual-models-model4-temp-info")

  snapshotTableNode <- results[["results"]][["individualModels"]][["collection"]][["individualModels_model4"]][["collection"]][["individualModels_model4_tempPriors"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-1-individual-models-model4-temp-priors")

  snapshotTableNode <- results[["results"]][["mainSummary"]][["collection"]][["mainSummary_averagedSummary"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-1-averaged-summary")

  snapshotTableNode <- results[["results"]][["mainSummary"]][["collection"]][["mainSummary_conditionalSummary"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-1-conditional-summary")

  snapshotTableNode <- results[["results"]][["mainSummary"]][["collection"]][["mainSummary_modelsSummary"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-1-models-summary")

  snapshotTableNode <- results[["results"]][["mainSummary"]][["collection"]][["mainSummary_overallSummary"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-1-overall-summary")

})

test_that("RobustBayesianModelAveragedTTest (analysis 2) results match", {

  # Load from JASP example file
  jaspFile <- testthat::test_path("..", "..", "examples", "Model-Averaged Bayesian t-Tests.jasp")
  opts <- jaspTools::analysisOptions(jaspFile)[[2]]
  dataset <- jaspTools::extractDatasetFromJASPFile(jaspFile)

  # Encode and run analysis
  encoded <- jaspTools:::encodeOptionsAndDataset(opts, dataset)
  set.seed(1)
  results <- jaspTools::runAnalysis("RobustBayesianModelAveragedTTest", encoded$dataset, encoded$options, encodedDataset = TRUE)

  # manual tests for complete output, MCMC sampling via Stan does not match across OS, tests generated on windows
  expect_equal(results$status, "complete")
  skip_on_os(os = c("mac", "linux"))

  snapshotTableNode <- results[["results"]][["diagnostics"]][["collection"]][["diagnostics_diagosticsTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-2-diagnostics-diagostics")

  plotName <- results[["results"]][["estimatesPlots"]][["collection"]][["estimatesPlots_delta"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-2_figure-1_model-averaged-effect-size-estimate")

  plotName <- results[["results"]][["estimatesPlots"]][["collection"]][["estimatesPlots_nu"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-2_figure-2_model-averaged-outliers-estimate-degrees-of-freedom-")

  plotName <- results[["results"]][["estimatesPlots"]][["collection"]][["estimatesPlots_rho"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-2_figure-3_model-averaged-heterogeneity-estimate-precision-allocation-")

  snapshotTableNode <- results[["results"]][["individualModels"]][["collection"]][["individualModels_model1"]][["collection"]][["individualModels_model1_tempInfo"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-2-individual-models-model1-temp-info")

  snapshotTableNode <- results[["results"]][["individualModels"]][["collection"]][["individualModels_model1"]][["collection"]][["individualModels_model1_tempPriors"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-2-individual-models-model1-temp-priors")

  snapshotTableNode <- results[["results"]][["individualModels"]][["collection"]][["individualModels_model2"]][["collection"]][["individualModels_model2_tempCoef"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-2-individual-models-model2-temp-coef")

  snapshotTableNode <- results[["results"]][["individualModels"]][["collection"]][["individualModels_model2"]][["collection"]][["individualModels_model2_tempInfo"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-2-individual-models-model2-temp-info")

  snapshotTableNode <- results[["results"]][["individualModels"]][["collection"]][["individualModels_model2"]][["collection"]][["individualModels_model2_tempPriors"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-2-individual-models-model2-temp-priors")

  snapshotTableNode <- results[["results"]][["individualModels"]][["collection"]][["individualModels_model3"]][["collection"]][["individualModels_model3_tempCoef"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-2-individual-models-model3-temp-coef")

  snapshotTableNode <- results[["results"]][["individualModels"]][["collection"]][["individualModels_model3"]][["collection"]][["individualModels_model3_tempInfo"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-2-individual-models-model3-temp-info")

  snapshotTableNode <- results[["results"]][["individualModels"]][["collection"]][["individualModels_model3"]][["collection"]][["individualModels_model3_tempPriors"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-2-individual-models-model3-temp-priors")

  snapshotTableNode <- results[["results"]][["individualModels"]][["collection"]][["individualModels_model4"]][["collection"]][["individualModels_model4_tempCoef"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-2-individual-models-model4-temp-coef")

  snapshotTableNode <- results[["results"]][["individualModels"]][["collection"]][["individualModels_model4"]][["collection"]][["individualModels_model4_tempInfo"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-2-individual-models-model4-temp-info")

  snapshotTableNode <- results[["results"]][["individualModels"]][["collection"]][["individualModels_model4"]][["collection"]][["individualModels_model4_tempPriors"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-2-individual-models-model4-temp-priors")

  snapshotTableNode <- results[["results"]][["individualModels"]][["collection"]][["individualModels_model5"]][["collection"]][["individualModels_model5_tempCoef"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-2-individual-models-model5-temp-coef")

  snapshotTableNode <- results[["results"]][["individualModels"]][["collection"]][["individualModels_model5"]][["collection"]][["individualModels_model5_tempInfo"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-2-individual-models-model5-temp-info")

  snapshotTableNode <- results[["results"]][["individualModels"]][["collection"]][["individualModels_model5"]][["collection"]][["individualModels_model5_tempPriors"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-2-individual-models-model5-temp-priors")

  snapshotTableNode <- results[["results"]][["individualModels"]][["collection"]][["individualModels_model6"]][["collection"]][["individualModels_model6_tempCoef"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-2-individual-models-model6-temp-coef")

  snapshotTableNode <- results[["results"]][["individualModels"]][["collection"]][["individualModels_model6"]][["collection"]][["individualModels_model6_tempInfo"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-2-individual-models-model6-temp-info")

  snapshotTableNode <- results[["results"]][["individualModels"]][["collection"]][["individualModels_model6"]][["collection"]][["individualModels_model6_tempPriors"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-2-individual-models-model6-temp-priors")

  snapshotTableNode <- results[["results"]][["individualModels"]][["collection"]][["individualModels_model7"]][["collection"]][["individualModels_model7_tempCoef"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-2-individual-models-model7-temp-coef")

  snapshotTableNode <- results[["results"]][["individualModels"]][["collection"]][["individualModels_model7"]][["collection"]][["individualModels_model7_tempInfo"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-2-individual-models-model7-temp-info")

  snapshotTableNode <- results[["results"]][["individualModels"]][["collection"]][["individualModels_model7"]][["collection"]][["individualModels_model7_tempPriors"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-2-individual-models-model7-temp-priors")

  snapshotTableNode <- results[["results"]][["individualModels"]][["collection"]][["individualModels_model8"]][["collection"]][["individualModels_model8_tempCoef"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-2-individual-models-model8-temp-coef")

  snapshotTableNode <- results[["results"]][["individualModels"]][["collection"]][["individualModels_model8"]][["collection"]][["individualModels_model8_tempInfo"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-2-individual-models-model8-temp-info")

  snapshotTableNode <- results[["results"]][["individualModels"]][["collection"]][["individualModels_model8"]][["collection"]][["individualModels_model8_tempPriors"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-2-individual-models-model8-temp-priors")

  snapshotTableNode <- results[["results"]][["mainSummary"]][["collection"]][["mainSummary_averagedSummary"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-2-averaged-summary")

  snapshotTableNode <- results[["results"]][["mainSummary"]][["collection"]][["mainSummary_conditionalSummary"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-2-conditional-summary")

  snapshotTableNode <- results[["results"]][["mainSummary"]][["collection"]][["mainSummary_modelsSummary"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-2-models-summary")

  snapshotTableNode <- results[["results"]][["mainSummary"]][["collection"]][["mainSummary_overallSummary"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-2-overall-summary")

})

