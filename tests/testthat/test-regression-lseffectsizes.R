test_that("The population effect size uses the experimental minus control mean", {
  withr::local_package("jaspBase")
  options <- jaspTools::analysisOptions("LSeffectSizes")
  options$effectSize <- "delta"
  options$inputPopulation <- TRUE
  options$muC <- 12
  options$muE <- 10
  options$sigma <- 4
  options$simulateData <- FALSE

  results <- jaspTools::runAnalysis("LSeffectSizes", options = options, view = FALSE)
  expect_equal(results$status, "complete")
  table <- results$results$deltaTable$collection$deltaTable_statisticsTable
  expect_equal(table$data[[1]]$population, -0.5)
})
