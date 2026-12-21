context("Other: Truncated Bayesian Model-Averaged T-Test")

# This test file was auto-generated from a JASP example file.
# The JASP file is stored in tests/testthat/jaspfiles/other/.

# Check the summaries against the current fit on every platform. The seeded
# numerical references below are specific to the Windows Stan toolchain.
expectTruncatedSummaries <- function(results, checkModels = FALSE) {
  fits <- Filter(function(x) inherits(x, "RoBTT"), results$state$other)
  expect_length(fits, 1L)
  fit <- fits[[1L]]
  tables <- results$results$mainSummary$collection
  rows <- tables$mainSummary_averagedSummary$data
  draws <- fit$RoBTT$posteriors
  ratio <- function(rho) sqrt(rho / (1 - rho))
  probs <- c(0.025, 0.5, 0.975)
  for (i in 1:2) {
    x <- if (i == 1L) draws$delta else draws$rho
    bounds <- stats::quantile(x, probs, names = FALSE)
    if (i == 2L) {
      x <- ratio(x)
      bounds <- ratio(bounds)
    }
    expect_equal(rows[[i]]$mean, mean(x), tolerance = 1e-10)
    expect_equal(c(rows[[i]]$lowerCI, rows[[i]]$median, rows[[i]]$upperCI), bounds, tolerance = 1e-10)
  }

  # Both examples use four equally weighted models. Models 3 and 4 include
  # an effect, and models 2 and 4 allow different variances.
  logml <- vapply(fit$models, function(x) x$marglik$logml, numeric(1L))
  expect_length(logml, 4L)
  prior <- vapply(fit$models, function(x) x$prior_weights, numeric(1L))
  prior <- prior / sum(prior)
  expect_equal(prior, rep(0.25, 4L))
  weights <- exp(logml - max(logml)) * prior
  posterior <- weights / sum(weights)
  odds <- function(p) p / (1 - p)
  if (checkModels) {
    models <- tables$mainSummary_modelsSummary$data
    expect_equal(vapply(models, "[[", numeric(1L), "marglik"), logml, tolerance = 1e-10)
    expect_equal(vapply(models, "[[", numeric(1L), "postProb"), posterior, tolerance = 1e-10)
    expect_equal(vapply(models, "[[", numeric(1L), "BF"), odds(posterior) / odds(prior), tolerance = 1e-10)
  }
  overall <- tables$mainSummary_overallSummary$data
  priorIncluded <- c(sum(prior[3:4]), sum(prior[c(2, 4)]))
  included <- c(sum(posterior[3:4]), sum(posterior[c(2, 4)]))
  expect_equal(vapply(overall, "[[", numeric(1L), "postProb"), included, tolerance = 1e-10)
  expect_equal(vapply(overall, "[[", numeric(1L), "BF"), odds(included) / odds(priorIncluded), tolerance = 1e-10)
}

test_that("TruncatedBayesianModelAveragedTTest (analysis 2) results match", {

  # Load from JASP example file
  jaspFile <- jaspTools::examplePath("Truncated Bayesian Model-Averaged T-Test.jasp", source = "other")
  opts <- jaspTools::analysisOptions(jaspFile)[[2]]
  dataset <- jaspTools::extractDatasetFromJASPFile(jaspFile)

  # Encode and run analysis
  encoded <- jaspTools:::encodeOptionsAndDataset(opts, dataset)
  withr::local_seed(1, .rng_sample_kind = "Rounding")
  results <- jaspTools::runAnalysis("TruncatedBayesianModelAveragedTTest", encoded$dataset, encoded$options, encodedDataset = TRUE)
  expect_equal(results$status, "complete")
  expectTruncatedSummaries(results)
  skip_on_os(os = c("mac", "linux")) # MCMC sampling via Stan does not match across OS, tests generated on windows

  table <- results[["results"]][["mainSummary"]][["collection"]][["mainSummary_averagedSummary"]][["data"]]
  jaspTools::expect_equal_tables(table,
    list(-0.189216461814687, -0.0581731403991739, -0.0334032180967851, "Effect size (<unicode>)",
     0, 0.974735435879129, 0.998741729818705, 1, "Standard deviation ratio",
     1))

  snapshotTableNode <- results[["results"]][["mainSummary"]][["collection"]][["mainSummary_overallSummary"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-2-overall-summary")

})

test_that("TruncatedBayesianModelAveragedTTest (analysis 3) results match", {

  # Load from JASP example file
  jaspFile <- jaspTools::examplePath("Truncated Bayesian Model-Averaged T-Test.jasp", source = "other")
  opts <- jaspTools::analysisOptions(jaspFile)[[3]]
  dataset <- jaspTools::extractDatasetFromJASPFile(jaspFile)

  # Encode and run analysis
  encoded <- jaspTools:::encodeOptionsAndDataset(opts, dataset)
  withr::local_seed(1, .rng_sample_kind = "Rounding")
  results <- jaspTools::runAnalysis("TruncatedBayesianModelAveragedTTest", encoded$dataset, encoded$options, encodedDataset = TRUE)

  # manual tests for complete output, MCMC sampling via Stan does not match across OS, tests generated on windows
  expect_equal(results$status, "complete")
  expectTruncatedSummaries(results, checkModels = TRUE)
  skip_on_os(os = c("mac", "linux"))

  table <- results[["results"]][["mainSummary"]][["collection"]][["mainSummary_averagedSummary"]][["data"]]
  jaspTools::expect_equal_tables(table,
    list(-0.191683830858163, -0.0759927203414378, -0.0829478176222984,
     "Effect size (<unicode>)", 0, 0.973696137081023, 0.998653530930633,
     1, "Standard deviation ratio", 1))

  table <- results[["results"]][["mainSummary"]][["collection"]][["mainSummary_modelsSummary"]][["data"]]
  jaspTools::expect_equal_tables(table,
    list(1.28086532860982, "truncated normal", -940.901855379358, 1, 0.299207106574804,
     "Spike(0)", "Spike(0.5)", 0.25, 0.0503212052455328, "truncated normal",
     -943.799811711642, 2, 0.0164970184644873, "Spike(0)", "Beta(1, 1)",
     0.25, 5.53893785776337, "truncated normal", -940.128069965601,
     3, 0.648668247740883, "Cauchy(0, 0.71)[-Inf, 0]", "Spike(0.5)",
     0.25, 0.110831546689182, "truncated normal", -943.029869994706,
     4, 0.0356276272198448, "Cauchy(0, 0.71)[-Inf, 0]", "Beta(1, 1)",
     0.25))

  table <- results[["results"]][["mainSummary"]][["collection"]][["mainSummary_overallSummary"]][["data"]]
  jaspTools::expect_equal_tables(table,
    list(2.16752275528711, "2/4", 0.684295874960728, 0.5, "Effect", 0.0549910338390006,
     "2/4", 0.0521246456843321, 0.5, "Heterogeneity"))

})

